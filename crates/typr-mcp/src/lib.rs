//! MCP server exposing the TypR compiler to AI agents.
//!
//! Runs over stdio (wired as the `typr mcp` subcommand — never an
//! `npx`/`sh -c` one-liner, see the crate-level design notes) and offers
//! `check` (type-check only) and `build` (transpile to R) tools, both
//! in-process: no filesystem, no project directory, no `.typr_cache`. They
//! reuse the same inlined-context recipe as `typr-wasm`'s `compile`/
//! `typeCheck` (the browser playground), which is the proof this works
//! without I/O.
//!
//! It also serves read-only **resources**, kept in-process the same way
//! `STD_R` is: a vendored snapshot (`data/*.md`, `include_str!`'d below), not
//! a live fetch from the docs site. These snapshots must be refreshed by hand
//! from `typr.github.io/docs/...` whenever the source page changes; a full
//! checkout test catches drift when both repositories are present.
//!
//! `typr://lexicon` and `typr://operators` are the generated reference
//! tables published at `typr.github.io/docs/reference/{lexicon,operators}.md`
//! (themselves regenerated there by `npm run syntax:reference`), so an agent
//! that hits an unfamiliar sigil or operator in a `check`/`build` diagnostic
//! (say `?B` or `|>`) can look it up without leaving the MCP session or
//! guessing.
//!
//! `typr://pitfalls`, `typr://escape-hatches` and `typr://cheatsheet` are
//! aimed the other direction: not "what does this diagnostic mean" but "how
//! do I write this idiomatically" — known parser gotchas
//! (`docs/concepts/known-pitfalls.md`), the sanctioned ways to drop out of
//! the type system (`docs/reference/escape-hatches.md`), and a side-by-side
//! R/TypR comparison (`docs/reference/cheatsheet.md`).
//!
//! `typr://release-notes` summarises what changed in this release since the
//! previous one (`data/release-notes.md`, rewritten at each release).
//!
//! A third tool, `explain`, takes a diagnostic `code` (`T0xx`/`S0xx`, as
//! returned by `check`/`build`) and returns a longer explanation plus a
//! minimal before/after example, for every code in [`explain::ENTRIES`] —
//! see that module's docs for the handful of declared-but-dead codes it
//! doesn't (and can't) cover.
//!
//! `report_issue` and the local session log close the feedback loop — see
//! [`feedback`] for what is recorded, where, and how to turn it off
//! (`TYPR_MCP_LOG=off`).
//!
//! The `tutor_*` tools and the `tutor` prompt run the TypR tutor (see
//! [`tutor`]), an interactive course for newcomers shared with the
//! `typr tutor` terminal command: same lessons, same compiler-backed grading.
//!
//! Type checking is recursive, so a long-lived server must drive it from a
//! large-stack thread — see [`run_stdio`].
//!
//! ## Client configuration
//!
//! Point an MCP client at the `typr` binary with the `mcp` argument. After
//! `cargo install typr`, that's just:
//!
//! ```json
//! {
//!   "mcpServers": {
//!     "typr": {
//!       "command": "typr",
//!       "args": ["mcp"]
//!     }
//!   }
//! }
//! ```
//!
//! Building from a local checkout instead? Point `command` at
//! `target/debug/typr` (or `target/release/typr`).

use rmcp::handler::server::wrapper::{Json, Parameters};
use rmcp::model::{
    GetPromptRequestParams, GetPromptResponse, GetPromptResult, ListPromptsResult, ListResourcesResult,
    PaginatedRequestParams, Prompt, PromptArgument, PromptMessage, ReadResourceRequestParams, ReadResourceResponse,
    ReadResourceResult, Resource, ResourceContents, Role, ServerCapabilities, ServerInfo,
};
use rmcp::service::{RequestContext, RoleServer};
use rmcp::transport::stdio;
use rmcp::ErrorData as McpError;
use rmcp::{tool, tool_handler, tool_router, ServerHandler, ServiceExt};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

mod explain;
mod feedback;
pub mod ledger;
pub mod tutor;

use std::sync::Arc;
use std::time::Instant;

use feedback::{ReportParams, ReportResult, SessionLog};

use typr_core::components::context::config::{Config, Environment};
use typr_core::components::error_message::help_data::register_source;
use typr_core::components::error_message::syntax_error::SyntaxError;
use typr_core::components::error_message::type_error::TypeError;
use typr_core::components::error_message::typr_error::TypRError;
use typr_core::parsing::parse_from_string_with_errors;
use typr_core::processes::schema::export_schema;
use typr_core::processes::schema::gen_annotations::check_annotations;
use typr_core::processes::type_checking::type_checker::TypeChecker;

/// Standard library R code (embedded at compile time): a vendored copy of
/// `typr-cli/configs/src/std.R`, same source `typr-wasm` inlines into its
/// `compile()` output. Vendored (rather than `include_str!`'d across the
/// crate boundary like `typr-wasm` does) because `cargo publish` packages
/// each crate in isolation and can't reach a sibling crate's files —
/// `tests::vendored_std_r_matches_typr_cli` catches drift between the two
/// copies whenever `cargo test --workspace` runs in the full checkout.
const STD_R: &str = include_str!("../data/std.R");

/// Vendored snapshot of `typr.github.io/docs/reference/lexicon.md` — see the
/// resync note in the crate-level docs above.
const LEXICON_MD: &str = include_str!("../data/lexicon.md");

/// Vendored snapshot of `typr.github.io/docs/reference/operators.md` — see
/// the resync note in the crate-level docs above.
const OPERATORS_MD: &str = include_str!("../data/operators.md");

/// Vendored snapshot of the stdlib markdown digest, generated by
/// `typr std doc --format md --output crates/typr-mcp/data/stdlib.md`.
/// Refresh by re-running that command after any change to `configs/std/*.ty`.
const STDLIB_MD: &str = include_str!("../data/stdlib.md");

/// Vendored snapshot of `typr.github.io/docs/concepts/known-pitfalls.md`.
const PITFALLS_MD: &str = include_str!("../data/pitfalls.md");

/// Vendored snapshot of `typr.github.io/docs/reference/escape-hatches.md`.
const ESCAPE_HATCHES_MD: &str = include_str!("../data/escape-hatches.md");

/// Vendored snapshot of `typr.github.io/docs/reference/cheatsheet.md`.
const CHEATSHEET_MD: &str = include_str!("../data/cheatsheet.md");

/// What changed in this release since the previous one; rewritten at each release.
const RELEASE_NOTES_MD: &str = include_str!("../data/release-notes.md");

/// Index of every page on `typr.github.io/docs/` (title, Diátaxis category,
/// one-line description, canonical URL) — generated from each page's
/// frontmatter, not hand-typed. Unlike the other vendored snapshots this one
/// has no full page content, only enough to route a question to the right
/// URL; [`search_docs`] parses it at request time. Regenerate with the
/// one-off script noted in that function's docs whenever a page is added,
/// removed, or its title/description frontmatter changes.
/// Vendored snapshot of the "What an agent does" section of
/// `rfcs/0037-project-ledger.md`: the protocol for changing a project that has `spec/`, `rfcs/`,
/// `decisions/` or `cases/`. `tests::workflow_snapshot_matches_the_rfc` catches drift.
const WORKFLOW_MD: &str = include_str!("../data/workflow.md");

const DOCS_INDEX_MD: &str = include_str!("../data/docs-index.md");

const LEXICON_URI: &str = "typr://lexicon";
const OPERATORS_URI: &str = "typr://operators";
const STDLIB_URI: &str = "typr://stdlib";
const PITFALLS_URI: &str = "typr://pitfalls";
const ESCAPE_HATCHES_URI: &str = "typr://escape-hatches";
const CHEATSHEET_URI: &str = "typr://cheatsheet";
const RELEASE_NOTES_URI: &str = "typr://release-notes";
const DOCS_INDEX_URI: &str = "typr://docs-index";
const WORKFLOW_URI: &str = "typr://workflow";

fn syntax_resources() -> Vec<Resource> {
    vec![
        Resource::new(LEXICON_URI, "lexicon")
            .with_title("Lexicon & Literals")
            .with_description(
                "TypR's literals, identifier casing rules, and the full reserved-word table \
                 (keywords, annotations, primitive/built-in types, kind sigils), generated \
                 from the compiler's syntax manifest.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(OPERATORS_URI, "operators")
            .with_title("Operators & Precedence")
            .with_description(
                "Every TypR operator, grouped by role, plus the four-level precedence table \
                 (member access/pipe binds tighter than arithmetic, unlike most languages), \
                 generated from the compiler's syntax manifest.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(STDLIB_URI, "stdlib")
            .with_title("Standard Library Signatures")
            .with_description(
                "Typed signatures for the R standard library (base, stats, utils) and TypR's \
                 own built-in functions, grouped by package. Includes tier badges (T1=compiler, \
                 T2=doc), parameter docs, and one example per function.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(PITFALLS_URI, "pitfalls")
            .with_title("Known Pitfalls")
            .with_description(
                "Common parser pitfalls and ambiguities (semicolon swallowing, '//' not being \
                 a comment, single '=' never being a comparison, record vs tuple shape rules, \
                 minimum type-alias name length) plus a style rule: alias a structural type as \
                 soon as it appears in a function's first parameter. Worth a read before \
                 writing TypR, not just after a diagnostic.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(ESCAPE_HATCHES_URI, "escape-hatches")
            .with_title("Escape Hatches")
            .with_description(
                "The sanctioned ways to drop out of TypR's type system to write raw R or \
                 JavaScript ('extern', untyped 'function(...)' values, 'R { }' blocks) — what \
                 each one checks and what it doesn't. Use them only for the smallest \
                 unavoidable interop fragment; do not wrap a whole typed function body in \
                 `R { ... }` when typed TypR or `typr://stdlib` can express it.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(CHEATSHEET_URI, "cheatsheet")
            .with_title("TypR vs R Cheatsheet")
            .with_description(
                "Side-by-side comparison of idiomatic R and idiomatic TypR across syntax, \
                 typing, naming, sum types, dispatch, interfaces, pattern matching, \
                 refinements and data validation — useful \
                 for writing TypR that looks like TypR instead of R with type annotations \
                 bolted on.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(RELEASE_NOTES_URI, "release-notes")
            .with_title("Release Notes")
            .with_description(
                "What changed in this TypR release since the previous one: new behaviour \
                 and fixes, with the RFCs behind them.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(WORKFLOW_URI, "workflow")
            .with_title("Project ledger workflow")
            .with_description(
                "How to change a project that has spec/, rfcs/, decisions/ or cases/: ground \
                 rules (never edit spec/ or spec.lock, never accept a decision, propose \
                 instead), and the steps for an incoming RFC, a spec change, an implementation, \
                 a choice to make, a surprise, and a release.",
            )
            .with_mime_type("text/markdown"),
        Resource::new(DOCS_INDEX_URI, "docs-index")
            .with_title("Documentation Index")
            .with_description(
                "Every page on typr.github.io/docs/ with its title, category, one-line \
                 description and URL — for browsing the full table at once. Prefer the \
                 `docs_search` tool to find a specific page by keyword.",
            )
            .with_mime_type("text/markdown"),
    ]
}

fn read_syntax_resource(uri: &str) -> Result<ReadResourceResult, McpError> {
    let text = match uri {
        LEXICON_URI => LEXICON_MD,
        OPERATORS_URI => OPERATORS_MD,
        STDLIB_URI => STDLIB_MD,
        PITFALLS_URI => PITFALLS_MD,
        ESCAPE_HATCHES_URI => ESCAPE_HATCHES_MD,
        CHEATSHEET_URI => CHEATSHEET_MD,
        RELEASE_NOTES_URI => RELEASE_NOTES_MD,
        DOCS_INDEX_URI => DOCS_INDEX_MD,
        WORKFLOW_URI => WORKFLOW_MD,
        _ => {
            return Err(McpError::invalid_params(format!("unknown resource uri: {uri}"), None));
        }
    };
    Ok(ReadResourceResult::new(vec![
        ResourceContents::text(text, uri).with_mime_type("text/markdown")
    ]))
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct CheckParams {
    /// TypR source code to type-check.
    pub source: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct Diagnostic {
    /// Stable error code (`T0xx` for type errors, `S0xx` for syntax errors) —
    /// see `TypeError::code`/`SyntaxError::code` in typr-core.
    pub code: String,
    pub message: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct CheckResult {
    pub ok: bool,
    pub diagnostics: Vec<Diagnostic>,
    /// Warnings about the `#! gen` annotations (`T058`-`T062`); they leave `ok`
    /// true.
    pub warnings: Vec<Diagnostic>,
}

/// Turn a `catch_unwind` payload into a `Diagnostic`.
///
/// The parser raises a handful of syntax errors via `std::panic::panic_any`
/// instead of the recoverable `push_parse_error` path (`FunctionWithoutType`,
/// `FunctionWithoutReturnType` in `parsing/elements.rs`; a `TypeError::WrongExpression`
/// in `parsing/operation_priority.rs`) — same two call sites `typr-cli`'s
/// `standard_library.rs` already has to work around. `check`/`build` must
/// never let one of these escape as an unhandled panic: unlike the CLI's
/// batch tooling, this runs in a long-lived server process where a crash
/// takes down every in-flight request, not just the offending one.
fn panic_payload_diagnostic(payload: Box<dyn std::any::Any + Send>) -> Diagnostic {
    if let Some(e) = payload.downcast_ref::<SyntaxError>() {
        return Diagnostic {
            code: e.code().to_string(),
            message: e.simple_message(),
        };
    }
    if let Some(e) = payload.downcast_ref::<TypeError>() {
        return Diagnostic {
            code: e.code().to_string(),
            message: e.simple_message(),
        };
    }
    let message = payload
        .downcast_ref::<&str>()
        .map(|s| s.to_string())
        .or_else(|| payload.downcast_ref::<String>().cloned())
        .unwrap_or_else(|| "internal parser error".to_string());
    Diagnostic {
        code: "S000".to_string(),
        message,
    }
}

fn check_source(source: &str) -> CheckResult {
    check_source_as(source, "main.ty")
}

/// [`check_source`], with `file_name` in the diagnostics instead of `main.ty`.
fn check_source_as(source: &str, file_name: &str) -> CheckResult {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| check_source_inner(source, file_name))) {
        Ok(result) => result,
        Err(payload) => CheckResult {
            ok: false,
            diagnostics: vec![panic_payload_diagnostic(payload)],
            warnings: Vec::new(),
        },
    }
}

fn check_source_inner(source: &str, file_name: &str) -> CheckResult {
    let parsed = parse_from_string_with_errors(source, file_name);
    if parsed.has_errors() {
        let diagnostics = parsed
            .errors
            .into_iter()
            .map(|e| {
                let err = TypRError::syntax_error(e);
                Diagnostic {
                    code: err.code().to_string(),
                    message: err.simple_message(),
                }
            })
            .collect();
        return CheckResult {
            ok: false,
            diagnostics,
            warnings: Vec::new(),
        };
    }

    // Same Environment::Wasm context typr-wasm's type_check() builds: all
    // modules inlined, no source() calls, nothing read from disk.
    let context = Config::default().set_environment(Environment::Wasm).to_context();
    // `#!` annotations are read back from the source.
    register_source(file_name, source);
    let type_checker = TypeChecker::new(context).typing_no_panic(&parsed.ast);

    let diagnostics = type_checker
        .get_errors()
        .iter()
        .map(|e| Diagnostic {
            code: e.code().to_string(),
            message: e.simple_message(),
        })
        .collect();

    let warnings = if type_checker.has_errors() {
        Vec::new()
    } else {
        check_annotations(&type_checker.get_context(), &parsed.ast)
            .iter()
            .map(|w| Diagnostic {
                code: w.code().to_string(),
                message: w.simple_message(),
            })
            .collect()
    };

    CheckResult {
        ok: !type_checker.has_errors(),
        diagnostics,
        warnings,
    }
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct BuildResult {
    pub ok: bool,
    /// Generated R code, with the standard library, type annotations, and
    /// generic function dispatchers inlined — produced even when
    /// `diagnostics` is non-empty (best-effort transpilation, same as
    /// `typr-wasm`'s `compile()`).
    pub r_code: String,
    pub diagnostics: Vec<Diagnostic>,
}

fn build_source(source: &str) -> BuildResult {
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| build_source_inner(source))) {
        Ok(result) => result,
        Err(payload) => BuildResult {
            ok: false,
            r_code: String::new(),
            diagnostics: vec![panic_payload_diagnostic(payload)],
        },
    }
}

fn build_source_inner(source: &str) -> BuildResult {
    let parsed = parse_from_string_with_errors(source, "main.ty");
    if parsed.has_errors() {
        let diagnostics = parsed
            .errors
            .into_iter()
            .map(|e| {
                let err = TypRError::syntax_error(e);
                Diagnostic {
                    code: err.code().to_string(),
                    message: err.simple_message(),
                }
            })
            .collect();
        return BuildResult {
            ok: false,
            r_code: String::new(),
            diagnostics,
        };
    }

    // Same Environment::Wasm context check_source() builds.
    let context = Config::default().set_environment(Environment::Wasm).to_context();
    let type_checker = TypeChecker::new(context).typing_no_panic(&parsed.ast);

    let diagnostics: Vec<Diagnostic> = type_checker
        .get_errors()
        .iter()
        .map(|e| Diagnostic {
            code: e.code().to_string(),
            message: e.simple_message(),
        })
        .collect();
    let ok = !type_checker.has_errors();

    // Transpile proceeds even with type errors (best-effort output), mirroring
    // typr-wasm's compile().
    let context = type_checker.get_context();
    let main_code = type_checker.transpile();
    let type_annotations = context.get_type_anotations();
    let generic_functions: String = context
        .get_all_generic_functions()
        .iter()
        .map(|(var, _)| var.get_name())
        .filter(|x| !x.contains("<-"))
        .map(|fn_name| {
            format!(
                "{} <- function(x, ...) UseMethod('{}', x)",
                fn_name,
                fn_name.replace("`", "")
            )
        })
        .collect::<Vec<_>>()
        .join("\n");

    let mut r_code = String::new();
    r_code.push_str("# === TypR Standard Library ===\n");
    r_code.push_str(STD_R);
    r_code.push_str("\n\n");
    if !generic_functions.trim().is_empty() {
        r_code.push_str("# === Generic Functions ===\n");
        r_code.push_str(&generic_functions);
        r_code.push_str("\n\n");
    }
    if !type_annotations.trim().is_empty() {
        r_code.push_str("# === Type Annotations ===\n");
        r_code.push_str(&type_annotations);
        r_code.push_str("\n\n");
    }
    r_code.push_str("# === Main Code ===\n");
    r_code.push_str(&main_code);

    BuildResult {
        ok,
        r_code,
        diagnostics,
    }
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct SchemaResult {
    pub ok: bool,
    /// The schema, in the format of `typr schema`: `{version, types}`. Absent
    /// when `diagnostics` is non-empty.
    pub schema: Option<serde_json::Value>,
    pub diagnostics: Vec<Diagnostic>,
    /// Warnings about the `#! gen` annotations; the schema is exported anyway.
    pub warnings: Vec<Diagnostic>,
}

fn schema_source(source: &str) -> SchemaResult {
    // `check` first: it reports syntax and type errors, panics included.
    let checked = check_source(source);
    if !checked.ok {
        return SchemaResult {
            ok: false,
            schema: None,
            diagnostics: checked.diagnostics,
            warnings: Vec::new(),
        };
    }
    let exported = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        // `#!` annotations are read back from the source.
        register_source("main.ty", source);
        let parsed = parse_from_string_with_errors(source, "main.ty");
        let context = Config::default().set_environment(Environment::Wasm).to_context();
        let type_checker = TypeChecker::new(context).typing_no_panic(&parsed.ast);
        let schema = export_schema(&type_checker.get_context(), &parsed.ast);
        serde_json::to_value(schema).expect("a schema is always serialisable")
    }));
    match exported {
        Ok(schema) => SchemaResult {
            ok: true,
            schema: Some(schema),
            diagnostics: Vec::new(),
            warnings: checked.warnings,
        },
        Err(payload) => SchemaResult {
            ok: false,
            schema: None,
            diagnostics: vec![panic_payload_diagnostic(payload)],
            warnings: Vec::new(),
        },
    }
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct ExplainParams {
    /// Diagnostic code to explain, e.g. "T001" or "S003" — the `code` field
    /// of a `check`/`build` diagnostic.
    pub code: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct ExplainResult {
    pub code: String,
    /// False if `code` isn't covered — practically only the handful of
    /// declared-but-dead codes `check`/`build` can never actually produce
    /// (see `explain::ENTRIES`'s module docs). The other fields are then
    /// absent; fall back to the diagnostic's own `message` from
    /// `check`/`build` in that case.
    pub found: bool,
    pub title: Option<String>,
    pub explanation: Option<String>,
    /// Minimal TypR source that reproduces this diagnostic.
    pub bad_example: Option<String>,
    /// The same source, fixed — type-checks cleanly.
    pub good_example: Option<String>,
}

fn explain_code(code: &str) -> ExplainResult {
    match explain::find(code) {
        Some(e) => ExplainResult {
            code: e.code.to_string(),
            found: true,
            title: Some(e.title.to_string()),
            explanation: Some(e.explanation.to_string()),
            bad_example: Some(e.bad.to_string()),
            good_example: Some(e.good.to_string()),
        },
        None => ExplainResult {
            code: code.to_string(),
            found: false,
            title: None,
            explanation: None,
            bad_example: None,
            good_example: None,
        },
    }
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct DocsSearchParams {
    /// Free-text query, e.g. "dplyr", "how do I embed a type", "match exhaustive".
    /// Matched case-insensitively, word by word, against each page's title,
    /// category, and description.
    pub query: String,
}

#[derive(Debug, Serialize, JsonSchema, PartialEq, Eq)]
pub struct DocMatch {
    pub title: String,
    /// Diátaxis category: Tutorial, How-To, Reference, Philosophy, or Deep Dive.
    pub category: String,
    pub description: String,
    pub url: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct DocsSearchResult {
    /// Up to 8 pages, best match first. Empty means no page's title,
    /// category or description contains any word of the query — try a
    /// broader or different term, or fall back to `typr://docs-index` to
    /// browse the full table.
    pub matches: Vec<DocMatch>,
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct WitnessParams {
    /// The witness: `#@` header lines, then TypR code.
    pub source: String,
    /// Texts of the contract files (`spec/*.spec.ty`) to put in scope, in order.
    #[serde(default)]
    pub contracts: Option<Vec<String>>,
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct LedgerLintParams {
    /// `decision`, `rfc`, `case` or `witness`.
    pub kind: String,
    /// The document's text.
    pub text: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct LedgerLintResult {
    /// No `error`-severity issue.
    pub ok: bool,
    pub issues: Vec<ledger::LintIssue>,
}

/// One row of the vendored `docs-index.md` table.
struct DocPage {
    title: String,
    category: String,
    description: String,
    url: String,
}

/// Split a `| a | b | c | d |` table row into its four cells, unescaping the
/// `\|` this table uses for a literal pipe inside a cell (see the generator
/// script noted below). Skips the header and `|---|---|---|---|` separator
/// rows, which have no ordinary characters between the pipes.
fn parse_docs_index() -> Vec<DocPage> {
    DOCS_INDEX_MD
        .lines()
        .filter(|line| line.starts_with('|') && !line.starts_with("|---"))
        .filter_map(|line| {
            let cells: Vec<String> = line
                .trim_matches('|')
                .split('|')
                .map(|cell| cell.trim().replace("\\|", "|"))
                .collect();
            match cells.as_slice() {
                [title, category, description, url] if title != "Title" => Some(DocPage {
                    title: title.clone(),
                    category: category.clone(),
                    description: description.clone(),
                    url: url.clone(),
                }),
                _ => None,
            }
        })
        .collect()
}

/// Score a page against a lowercase, whitespace-split query: 3 points per
/// query word found in the title, 1 point per word found in the category or
/// description. A page with no matching word scores 0 and is dropped.
fn score(page: &DocPage, query_words: &[&str]) -> u32 {
    let title = page.title.to_lowercase();
    let category = page.category.to_lowercase();
    let description = page.description.to_lowercase();
    query_words
        .iter()
        .map(|word| {
            let mut s = 0;
            if title.contains(word) {
                s += 3;
            }
            if category.contains(word) || description.contains(word) {
                s += 1;
            }
            s
        })
        .sum()
}

/// Find pages on `typr.github.io/docs/` relevant to a free-text query, so an
/// agent that hits a question `check`/`build`/`explain` and the other
/// resources can't answer (a tutorial's worth of context, design rationale,
/// a how-to for a specific R package) can redirect the user to the right
/// page instead of guessing or staying silent.
///
/// Regenerate `data/docs-index.md` after editing pages on the docs site:
/// there is no build-time link between the two repos, same as every other
/// vendored snapshot here. The generator is a one-off script (not checked
/// in) that reads each page's `title`/`description` frontmatter — see the
/// crate-level docs for the refresh convention; re-run the same script logic
/// if the docs site's page set changes.
fn search_docs(query: &str) -> DocsSearchResult {
    let query_words: Vec<String> = query.to_lowercase().split_whitespace().map(str::to_string).collect();
    let query_words: Vec<&str> = query_words.iter().map(String::as_str).collect();

    let mut scored: Vec<(u32, DocPage)> = parse_docs_index()
        .into_iter()
        .map(|page| (score(&page, &query_words), page))
        .filter(|(s, _)| *s > 0)
        .collect();
    scored.sort_by_key(|a| std::cmp::Reverse(a.0));

    let matches = scored
        .into_iter()
        .take(8)
        .map(|(_, page)| DocMatch {
            title: page.title,
            category: page.category,
            description: page.description,
            url: page.url,
        })
        .collect();

    DocsSearchResult { matches }
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct TutorLessonSummary {
    pub number: usize,
    pub title: String,
    pub goal: String,
    /// File name in a `typr tutor` workspace (`typr-tutor/<file>`), for a
    /// learner who also has the terminal version open.
    pub file: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct TutorLessonsResult {
    pub lessons: Vec<TutorLessonSummary>,
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct TutorLessonParams {
    /// Lesson number, starting at 1 (see `tutor_lessons`).
    pub lesson: usize,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct TutorDocLink {
    pub title: String,
    pub url: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct TutorLessonResult {
    pub number: usize,
    pub title: String,
    pub goal: String,
    pub file: String,
    /// The lesson file: prose in `#` comments, then the exercise code with
    /// its `???` gaps or bugs. Show it (or teach from it); the learner edits it.
    pub content: String,
    /// How many hints `tutor_hint` can give for this lesson.
    pub hint_count: usize,
    /// Pages to point the learner to once the lesson is passed.
    pub docs: Vec<TutorDocLink>,
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct TutorCheckParams {
    /// Lesson number, starting at 1.
    pub lesson: usize,
    /// The learner's version of the lesson file (comments may be kept).
    pub source: String,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct TutorCheckResult {
    #[serde(flatten)]
    pub grade: tutor::Grade,
    /// Present once the lesson is passed: where to read more, then the next
    /// lesson's number (absent after the last one).
    pub docs: Vec<TutorDocLink>,
    pub next_lesson: Option<usize>,
}

#[derive(Debug, Deserialize, JsonSchema)]
pub struct TutorHintParams {
    /// Lesson number, starting at 1.
    pub lesson: usize,
    /// Which hint, starting at 1. Hints go from vague to nearly the answer:
    /// ask for the next one only when the previous didn't unblock the learner.
    pub level: usize,
}

#[derive(Debug, Serialize, JsonSchema)]
pub struct TutorHintResult {
    pub lesson: usize,
    pub level: usize,
    pub hint: String,
    pub hint_count: usize,
}

fn unknown_lesson(number: usize) -> McpError {
    McpError::invalid_params(
        format!("no lesson {number}: lessons are numbered 1 to {}", tutor::LESSONS.len()),
        None,
    )
}

fn tutor_doc_links(lesson: &tutor::Lesson) -> Vec<TutorDocLink> {
    lesson
        .docs
        .iter()
        .map(|d| TutorDocLink {
            title: d.title.to_string(),
            url: d.url(),
        })
        .collect()
}

const TUTOR_PROMPT: &str = "You are the TypR tutor, the AI companion of `typr tutor` (TypR's \
answer to vimtutor). The learner knows some R and is discovering TypR, a typed superset of R \
that compiles to plain R.

How to teach:
- Follow the lessons in order unless the learner asks otherwise: `tutor_lessons` lists them, \
`tutor_lesson` returns a lesson file (prose in `#` comments, then an exercise with `???` gaps \
or a bug). Present the lesson in your own words, briefly, then show the exercise.
- The learner writes the code, not you. Never hand over a full solution unless they \
explicitly ask for it after trying. Prefer a question that points at the problem over the fix.
- Grade every attempt with `tutor_check` (pass the learner's code as-is). Rely on its verdict, \
not on your own reading: it runs the real compiler. When it fails, start from its `feedback`, \
and explain diagnostics with its `explanations` (or the `explain` tool) in plain words.
- When the learner is stuck, give hints with `tutor_hint`, one level at a time.
- When a lesson passes, celebrate briefly, then ALWAYS offer the `docs` links it returns and \
say in one sentence what each page will teach them: the tutor is a doorway into the \
documentation. Use `docs_search` for any question beyond the lesson.
- Encourage experiments: `check` and `build` (to see the generated R) work on any snippet.
- If the learner has a `typr-tutor/` folder from the terminal version, they can edit the \
lesson files there and you can read them; both versions grade the same way.
- If the compiler rejects code that the lesson says is valid, say so honestly and offer \
`report_issue`.
- Answer in the learner's language; keep code, keywords and error codes as they are.";

/// The server holds the session's interaction log (see [`feedback`]); the
/// tools themselves stay pure functions of their input.
#[derive(Clone, Default)]
pub struct TyprMcpServer {
    log: Arc<SessionLog>,
}

impl TyprMcpServer {
    /// Run `f`, then record its input and output in the session log.
    fn logged<I: Serialize, O: Serialize>(&self, kind: &str, name: &str, input: &I, f: impl FnOnce() -> O) -> O {
        let start = Instant::now();
        let output = f();
        self.log.record(
            kind,
            name,
            serde_json::to_value(input).unwrap_or_default(),
            serde_json::to_value(&output).unwrap_or_default(),
            start.elapsed().as_millis(),
        );
        output
    }
}

/// The sections of `workflow.md` for one intent: the heading prefixes under `####`.
fn workflow_sections(intent: &str) -> Option<(&'static str, &'static str)> {
    // (section heading, kickoff)
    Some(match intent {
        "rfc" => (
            "#### When an RFC comes in",
            "An RFC is coming in. Follow the steps above; stop with the gate-1 packet.",
        ),
        "spec" => (
            "#### When a spec comes in or changes",
            "A spec was written or changed. Type-check it, look for what makes it unimplementable, find the decision behind each change; stop with the gate-1 packet.",
        ),
        "implement" => (
            "#### When you implement after the lock",
            "Implement after the lock. Check the precondition first; spec/ is read-only.",
        ),
        "decide" => (
            "#### When you need to decide",
            "A choice has to be made. Classify it before making it.",
        ),
        "case" => (
            "#### When something surprising happens",
            "Something surprising happened. Make it a case, then try to reduce it.",
        ),
        "release" => (
            "#### At a release",
            "A release is being prepared. Take the facts from the ledger, never from diffs.",
        ),
        _ => return None,
    })
}

/// `heading` and everything up to the next `####` (or the end).
fn workflow_section(heading: &str) -> String {
    let mut out = String::new();
    let mut inside = false;
    for line in WORKFLOW_MD.lines() {
        if line.starts_with("#### ") {
            inside = line.trim() == heading;
        }
        if inside {
            out.push_str(line);
            out.push('\n');
        }
    }
    out.trim_end().to_string()
}

fn ground_rules() -> String {
    workflow_section("#### Ground rules, for every task")
}

impl TyprMcpServer {
    fn ledger_prompt(&self, request: &GetPromptRequestParams) -> Result<GetPromptResponse, McpError> {
        let arg = |name: &str| {
            request
                .arguments
                .as_ref()
                .and_then(|a| a.get(name))
                .and_then(|v| v.as_str())
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty())
        };
        let intent = arg("intent").ok_or_else(|| {
            McpError::invalid_params(
                "`intent` is required: rfc, spec, implement, decide, case or release",
                None,
            )
        })?;
        let (heading, kickoff) = workflow_sections(&intent).ok_or_else(|| {
            McpError::invalid_params(
                format!("unknown intent `{intent}`: expected rfc, spec, implement, decide, case or release"),
                None,
            )
        })?;
        let reference = arg("ref");
        self.log.record(
            "prompt",
            "ledger",
            serde_json::json!({ "intent": intent, "ref": reference }),
            serde_json::Value::Null,
            0,
        );
        let mut kickoff = kickoff.to_string();
        if let Some(r) = &reference {
            kickoff.push_str(&format!(" Subject: `{r}`."));
        }
        kickoff.push_str(
            " The full protocol is the `typr://workflow` resource. You reach the ledger through the `typr` CLI, not through this server.",
        );
        Ok(GetPromptResult::new(vec![
            PromptMessage::new_text(Role::User, ground_rules()),
            PromptMessage::new_text(Role::User, workflow_section(heading)),
            PromptMessage::new_text(Role::User, kickoff),
        ])
        .into())
    }
}

#[tool_router]
impl TyprMcpServer {
    pub fn new() -> Self {
        Self {
            log: Arc::new(SessionLog::from_env()),
        }
    }

    #[tool(description = "Type-check TypR source code in-process (no filesystem, no project \
        directory) and report diagnostics with stable error codes (T0xx for type errors, \
        S0xx for syntax errors).")]
    async fn check(&self, Parameters(CheckParams { source }): Parameters<CheckParams>) -> Json<CheckResult> {
        Json(
            self.logged("tool", "check", &serde_json::json!({ "source": source }), || {
                check_source(&source)
            }),
        )
    }

    #[tool(
        description = "Transpile TypR source code to R in-process (no filesystem, no project \
        directory), returning the generated R code — with the standard library, type \
        annotations, and generic function dispatchers inlined — plus any diagnostics found \
        while type-checking (stable T0xx/S0xx codes, same as `check`). `r_code` is produced \
        even when type errors are present, so callers should check `ok`/`diagnostics` before \
        trusting the output."
    )]
    async fn build(&self, Parameters(CheckParams { source }): Parameters<CheckParams>) -> Json<BuildResult> {
        let start = Instant::now();
        let result = build_source(&source);
        // The inlined std lib makes `r_code` large and identical across calls:
        // log only the user's part of it.
        let main_code = result.r_code.split("# === Main Code ===\n").nth(1).unwrap_or("");
        self.log.record(
            "tool",
            "build",
            serde_json::json!({ "source": source }),
            serde_json::json!({ "ok": result.ok, "diagnostics": result.diagnostics, "main_code": main_code }),
            start.elapsed().as_millis(),
        );
        Json(result)
    }

    #[tool(
        description = "Export the type declarations of TypR source code as a versioned JSON \
        schema (record and data frame fields, refinement intervals, literal unions, nesting, \
        `na`, and the `#!` annotations above each type). It describes data without containing \
        any: use it to learn the shape of a dataset without seeing the dataset. Returns \
        diagnostics instead when the source does not type-check."
    )]
    async fn schema(&self, Parameters(CheckParams { source }): Parameters<CheckParams>) -> Json<SchemaResult> {
        Json(
            self.logged("tool", "schema", &serde_json::json!({ "source": source }), || {
                schema_source(&source)
            }),
        )
    }

    #[tool(description = "Explain a TypR diagnostic code (T0xx/S0xx, from a `check`/`build` \
        diagnostic's `code` field) with a longer description of why the compiler rejects it \
        plus a minimal before/after TypR example. Covers every code the compiler can actually \
        produce — `found: false` means this code is declared but dead (unreachable in the \
        current compiler), so fall back to the short `message` `check`/`build` already returned.")]
    async fn explain(&self, Parameters(ExplainParams { code }): Parameters<ExplainParams>) -> Json<ExplainResult> {
        Json(
            self.logged("tool", "explain", &serde_json::json!({ "code": code }), || {
                explain_code(&code)
            }),
        )
    }

    #[tool(description = "Judge a witness: a small TypR program with a `#@witness <id>` / \
        `#@expect compiles|rejects <CODE>…` header (see `typr://workflow`). Parses the header, \
        type-checks `source` with the contract files in `contracts` (each the text of a \
        `spec/*.spec.ty`) in scope, and returns `{ declared, observed: { ok, codes }, agrees, \
        verdict }`. Verdicts name diagnostic codes, never message text. `#@expect runs` and the \
        stdout rules need R and return `unsupported_in_mcp`: use `typr ledger verdicts`.")]
    async fn witness(&self, Parameters(params): Parameters<WitnessParams>) -> Json<ledger::WitnessResult> {
        Json(self.logged(
            "tool",
            "witness",
            &serde_json::json!({ "source": params.source, "contracts": params.contracts }),
            || ledger::check_witness(&params.source, &params.contracts.clone().unwrap_or_default()),
        ))
    }

    #[tool(
        description = "Shape diagnostics for a ledger document before it is written. `kind` is \
        `decision` (the whole file, front matter included), `rfc`, `case` (the text of \
        `case.toml`) or `witness`. Reports missing fields, an empty `## Decision` on an accepted \
        entry, a missing `proposed_by`, a malformed origin, an unknown code in `#@expect`. Reads \
        the text only: it never touches the filesystem."
    )]
    async fn ledger_lint(
        &self,
        Parameters(params): Parameters<LedgerLintParams>,
    ) -> Result<Json<LedgerLintResult>, McpError> {
        let issues = ledger::lint(&params.kind, &params.text).map_err(|e| McpError::invalid_params(e, None))?;
        let ok = !issues.iter().any(|i| i.severity == "error");
        let result = LedgerLintResult { ok, issues };
        self.log.record(
            "tool",
            "ledger_lint",
            serde_json::json!({ "kind": params.kind }),
            serde_json::json!({ "ok": result.ok, "issues": result.issues.len() }),
            0,
        );
        Ok(Json(result))
    }

    #[tool(description = "Search typr.github.io/docs/ by keyword and get back matching pages \
        (title, Diátaxis category, one-line description, URL) — for a question `check`/ \
        `build`/`explain` and the other resources can't answer: a tutorial's worth of context, \
        design rationale, or a how-to for a specific R package (dplyr, Shiny, R6...). Redirect \
        the user to the returned URL (or fetch it, if the client has a web tool) rather than \
        guessing at content this server doesn't have. Empty `matches` means no page's title, \
        category or description contains any word of the query — try a broader term or read \
        `typr://docs-index` for the full table.")]
    async fn docs_search(
        &self,
        Parameters(DocsSearchParams { query }): Parameters<DocsSearchParams>,
    ) -> Json<DocsSearchResult> {
        Json(
            self.logged("tool", "docs_search", &serde_json::json!({ "query": query }), || {
                search_docs(&query)
            }),
        )
    }

    #[tool(
        description = "TypR tutor (an interactive course like vimtutor): list the lessons, in \
        order, with their number, title and goal. Use with the `tutor` prompt."
    )]
    async fn tutor_lessons(&self) -> Json<TutorLessonsResult> {
        Json(self.logged("tool", "tutor_lessons", &serde_json::Value::Null, || {
            TutorLessonsResult {
                lessons: tutor::LESSONS
                    .iter()
                    .map(|l| TutorLessonSummary {
                        number: l.number,
                        title: l.title.to_string(),
                        goal: l.goal.to_string(),
                        file: l.file_name(),
                    })
                    .collect(),
            }
        }))
    }

    #[tool(
        description = "TypR tutor: get one lesson file — its prose (in `#` comments) and its \
        exercise (code with `???` gaps or a bug for the learner to fix), plus the docs pages it \
        leads to. The learner writes the answer; grade it with `tutor_check`."
    )]
    async fn tutor_lesson(
        &self,
        Parameters(TutorLessonParams { lesson }): Parameters<TutorLessonParams>,
    ) -> Result<Json<TutorLessonResult>, McpError> {
        let l = tutor::find(lesson).ok_or_else(|| unknown_lesson(lesson))?;
        Ok(Json(self.logged(
            "tool",
            "tutor_lesson",
            &serde_json::json!({ "lesson": lesson }),
            || TutorLessonResult {
                number: l.number,
                title: l.title.to_string(),
                goal: l.goal.to_string(),
                file: l.file_name(),
                content: l.starter.to_string(),
                hint_count: l.hints.len(),
                docs: tutor_doc_links(l),
            },
        )))
    }

    #[tool(description = "TypR tutor: grade the learner's attempt at a lesson with the real \
        compiler. Returns `passed`, the compiler's `diagnostics`, longer `explanations` of their \
        codes, and `feedback` saying what is still missing in the tutor's words. Once passed, \
        `docs` lists the pages to read next and `next_lesson` the following lesson.")]
    async fn tutor_check(
        &self,
        Parameters(TutorCheckParams { lesson, source }): Parameters<TutorCheckParams>,
    ) -> Result<Json<TutorCheckResult>, McpError> {
        let l = tutor::find(lesson).ok_or_else(|| unknown_lesson(lesson))?;
        let input = serde_json::json!({ "lesson": lesson, "source": source });
        Ok(Json(self.logged("tool", "tutor_check", &input, || {
            let grade = tutor::grade(l, &source);
            let passed = grade.passed;
            TutorCheckResult {
                grade,
                docs: if passed { tutor_doc_links(l) } else { Vec::new() },
                next_lesson: tutor::find(lesson + 1).filter(|_| passed).map(|n| n.number),
            }
        })))
    }

    #[tool(
        description = "TypR tutor: get a hint for a lesson. Hints go from vague (level 1) to \
        nearly the answer (last level): give them one at a time, only as far as the learner \
        needs."
    )]
    async fn tutor_hint(
        &self,
        Parameters(TutorHintParams { lesson, level }): Parameters<TutorHintParams>,
    ) -> Result<Json<TutorHintResult>, McpError> {
        let l = tutor::find(lesson).ok_or_else(|| unknown_lesson(lesson))?;
        let index = level.clamp(1, l.hints.len()) - 1;
        Ok(Json(self.logged(
            "tool",
            "tutor_hint",
            &serde_json::json!({ "lesson": lesson, "level": level }),
            || TutorHintResult {
                lesson,
                level: index + 1,
                hint: l.hints[index].to_string(),
                hint_count: l.hints.len(),
            },
        )))
    }

    #[tool(
        description = "Prepare a bug report for the TypR team, ONLY when the user asks you to \
        report a problem (or agrees when you offer to). Use it for: valid code rejected, invalid \
        code accepted, an internal error (S000), wrong R output, a diagnostic/`explain` entry \
        that didn't help, or a missing feature/doc. `repro` must be ANONYMIZED: never the \
        user's code verbatim — rename identifiers, replace literals, drop unrelated lines until \
        it is a small generic snippet that still triggers the same behavior. Pass the original \
        failure's codes in `original_codes`; the repro is re-checked against them and \
        `reproduced: false` means it drifted — fix the repro and call again. Nothing is sent: \
        the result holds an `issue_url` (pre-filled GitHub issue) that you hand to the user to \
        open, review and submit, plus the local `report_path`."
    )]
    async fn report_issue(&self, Parameters(params): Parameters<ReportParams>) -> Json<ReportResult> {
        let result = feedback::build_report(&params, &self.log);
        self.log.record(
            "report",
            "report_issue",
            serde_json::json!({
                "title": params.title,
                "kind": params.kind,
                "repro": params.repro,
                "original_codes": params.original_codes,
            }),
            serde_json::json!({ "reproduced": result.reproduced, "report_path": result.report_path }),
            0,
        );
        Json(result)
    }
}

const SERVER_INSTRUCTIONS: &str = "TypR compiler tools. `check` type-checks TypR source and returns diagnostics \
     tagged with stable error codes. `build` does the same but also returns the \
     transpiled R code. `schema` exports the type declarations as JSON, to read \
     the shape of some data without seeing it. `explain` takes one of those codes and returns a longer \
     explanation plus a before/after example, for essentially every code the compiler \
     can produce — worth a try after any `check`/`build` diagnostic before guessing at \
     a fix from the short message alone. `docs_search` looks up typr.github.io/docs/ by \
     keyword and returns matching page titles/URLs — reach for it whenever the user's \
     question is broader than a diagnostic (a tutorial, design rationale, a how-to for \
     dplyr/Shiny/R6...) and redirect them to the URL instead of guessing; empty results \
     mean try a different term or browse `typr://docs-index`. Nine resources: \
     `typr://lexicon` and `typr://operators` hold the reference tables for TypR's \
     keywords, sigils and operators — read one when a diagnostic mentions a token whose \
     meaning is unclear. `typr://stdlib` holds typed signatures for the R standard \
     library and TypR's built-in functions, grouped by package with tier badges and \
     examples. `typr://pitfalls`, `typr://escape-hatches` and `typr://cheatsheet` are \
     worth reading before writing TypR, not just after a diagnostic: known parser \
     gotchas, the sanctioned ways to drop out of the type system, and a side-by-side \
     R/TypR comparison (including refined types such as `int & (> 0)` and data \
     validation) — read these to write idiomatic TypR instead of R with type \
     annotations bolted on. When writing TypR, prefer the concise `T?` for \
     `T | null`, `T~` for `T | na` and `T~?` for `T | na | null`, and use `[T]` for an arbitrary-length array; write `[#N, T]` \
     when a symbolic length must be named or related across a signature. Prefer typed TypR and functions from \
     `typr://stdlib`; before reaching for `R { ... }`, look for a typed stdlib or \
     TypR equivalent. Do not wrap a whole function body in `R { ... }`: keep a typed \
     signature, write the body in TypR when possible, and use `R { ... }`/`extern` \
     only for the smallest unavoidable interop fragment (NSE, formulas, an untyped \
     package call), converting values at the boundary. `typr://release-notes` lists what changed in this release \
     (new behaviour, fixes) — read it when code that worked on an older TypR behaves \
     differently. `typr://docs-index` lists every page on the docs site \
     with its URL, for browsing the full table `docs_search` searches over. \
     `report_issue` prepares a GitHub issue for the TypR team — the language is young, \
     so when a diagnostic looks wrong (valid code rejected, S000 internal error, R \
     output that misbehaves) or `explain`/the docs didn't get you unstuck, tell the user \
     and offer to report it; call it only once they agree, with an anonymized repro. \
     `tutor_lessons`/`tutor_lesson`/`tutor_check`/`tutor_hint` run an interactive TypR \
     course for newcomers (the `tutor` prompt explains how to teach it): when a user \
     wants to learn TypR, offer it. Before changing a project that has `spec/`, `rfcs/`, \
     `decisions/` or `cases/`, read `typr://workflow` and follow it: never edit `spec/` or \
     `spec.lock`, never accept a decision; propose instead. `witness` judges a witness \
     (a program with a declared verdict) and `ledger_lint` checks a decision, RFC, case or \
     witness before it is written; the `ledger` prompt gives the steps for one task.";

#[tool_handler]
impl ServerHandler for TyprMcpServer {
    fn get_info(&self) -> ServerInfo {
        ServerInfo::new(
            ServerCapabilities::builder()
                .enable_tools()
                .enable_resources()
                .enable_prompts()
                .build(),
        )
        .with_instructions(SERVER_INSTRUCTIONS)
    }

    async fn list_prompts(
        &self,
        _request: Option<PaginatedRequestParams>,
        _context: RequestContext<RoleServer>,
    ) -> Result<ListPromptsResult, McpError> {
        Ok(ListPromptsResult::with_all_items(vec![
            Prompt::new(
                "tutor",
                Some("Learn TypR step by step with an AI tutor: hands-on lessons graded by the real compiler, each one leading into the documentation."),
                Some(vec![PromptArgument::new("lesson")
                    .with_description("Lesson number to start from (default: 1).")
                    .with_required(false)]),
            )
            .with_title("TypR tutor"),
            Prompt::new(
                "ledger",
                Some("Change a project that has spec/, rfcs/, decisions/ or cases/ the safe way: the ground rules plus the steps for one task. You propose, a human signs."),
                Some(vec![
                    PromptArgument::new("intent")
                        .with_description("rfc, spec, implement, decide, case or release.")
                        .with_required(true),
                    PromptArgument::new("ref")
                        .with_description("A path or an id (an RFC file, a decision number, a case).")
                        .with_required(false),
                ]),
            )
            .with_title("Project ledger"),
        ]))
    }

    async fn get_prompt(
        &self,
        request: GetPromptRequestParams,
        _context: RequestContext<RoleServer>,
    ) -> Result<GetPromptResponse, McpError> {
        if request.name == "ledger" {
            return self.ledger_prompt(&request);
        }
        if request.name != "tutor" {
            return Err(McpError::invalid_params(
                format!("unknown prompt: {}", request.name),
                None,
            ));
        }
        let start = request
            .arguments
            .as_ref()
            .and_then(|args| args.get("lesson"))
            .and_then(|v| {
                v.as_u64()
                    .map(|n| n as usize)
                    .or_else(|| v.as_str()?.trim().parse().ok())
            })
            .unwrap_or(1);
        let lesson = tutor::find(start).ok_or_else(|| unknown_lesson(start))?;
        self.log.record(
            "prompt",
            "tutor",
            serde_json::json!({ "lesson": start }),
            serde_json::Value::Null,
            0,
        );
        let kickoff = format!(
            "Start the TypR tutor at lesson {} of {} (\"{}\"). Welcome me in two or three sentences, \
             tell me how the course works, then fetch the lesson with `tutor_lesson` and teach it.",
            lesson.number,
            tutor::LESSONS.len(),
            lesson.title
        );
        Ok(GetPromptResult::new(vec![
            PromptMessage::new_text(Role::User, TUTOR_PROMPT),
            PromptMessage::new_text(Role::User, kickoff),
        ])
        .into())
    }

    async fn list_resources(
        &self,
        _request: Option<PaginatedRequestParams>,
        _context: RequestContext<RoleServer>,
    ) -> Result<ListResourcesResult, McpError> {
        Ok(ListResourcesResult::with_all_items(syntax_resources()))
    }

    async fn read_resource(
        &self,
        request: ReadResourceRequestParams,
        _context: RequestContext<RoleServer>,
    ) -> Result<ReadResourceResponse, McpError> {
        let result = read_syntax_resource(&request.uri);
        // Log which resources the agent reads, not their (static) contents.
        self.log.record(
            "resource",
            &request.uri,
            serde_json::Value::Null,
            serde_json::json!({ "ok": result.is_ok() }),
            0,
        );
        result.map(Into::into)
    }
}

/// Run the MCP server over stdio until the client disconnects.
///
/// Type checking recurses over the AST, so callers should drive this future
/// from a thread with a large stack (the `typr lsp` subcommand sets up an
/// 8MB-stack tokio runtime for the same reason).
pub async fn run_stdio() -> anyhow::Result<()> {
    let service = TyprMcpServer::new().serve(stdio()).await?;
    service.waiting().await?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{
        build_source, check_source, explain, explain_code, parse_docs_index, read_syntax_resource, schema_source,
        search_docs, syntax_resources, CHEATSHEET_URI, DOCS_INDEX_URI, ESCAPE_HATCHES_URI, LEXICON_URI, OPERATORS_URI,
        PITFALLS_URI, RELEASE_NOTES_URI, SERVER_INSTRUCTIONS, STDLIB_URI,
    };
    use rmcp::model::ResourceContents;

    #[test]
    fn workflow_snapshot_matches_the_rfc() {
        let rfc = concat!(env!("CARGO_MANIFEST_DIR"), "/../../rfcs/0037-project-ledger.md");
        let Ok(rfc) = std::fs::read_to_string(rfc) else { return };
        let start = rfc.find("#### Ground rules, for every task").unwrap();
        let end = rfc.find("### Teaching it to an R user").unwrap();
        assert!(
            super::WORKFLOW_MD.contains(rfc[start..end].trim_end()),
            "crates/typr-mcp/data/workflow.md is out of sync with the \"What an agent does\" section of rfcs/0037-project-ledger.md"
        );
    }

    #[test]
    fn documentation_snapshots_match_the_site_when_checked_out() {
        let site = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../../typr.github.io/docs");
        let snapshots = [
            ("reference/lexicon.md", super::LEXICON_MD),
            ("reference/operators.md", super::OPERATORS_MD),
            ("concepts/known-pitfalls.md", super::PITFALLS_MD),
            ("reference/escape-hatches.md", super::ESCAPE_HATCHES_MD),
            ("reference/cheatsheet.md", super::CHEATSHEET_MD),
        ];
        for (relative, embedded) in snapshots {
            let path = site.join(relative);
            let Ok(source) = std::fs::read_to_string(&path) else {
                return;
            };
            assert_eq!(embedded, source, "MCP snapshot is stale: {}", path.display());
        }
    }

    #[test]
    fn workflow_resource_and_instructions() {
        let r = read_syntax_resource("typr://workflow").unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &r.contents[0] else {
            panic!()
        };
        assert!(text.contains("Never write the state"));
        assert!(SERVER_INSTRUCTIONS.contains("typr://workflow"));
        assert!(SERVER_INSTRUCTIONS.contains("`T?` for `T | null`"));
        assert!(SERVER_INSTRUCTIONS.contains("`T~` for `T | na`"));
        assert!(SERVER_INSTRUCTIONS.contains("`[#N, T]`"));
        assert_eq!(syntax_resources().len(), 9);
    }

    #[test]
    fn ledger_prompt_sections_exist_for_every_intent() {
        for intent in ["rfc", "spec", "implement", "decide", "case", "release"] {
            let (heading, _) = super::workflow_sections(intent).unwrap();
            assert!(!super::workflow_section(heading).is_empty(), "{intent}");
        }
        assert!(super::ground_rules().contains("Never accept"));
        assert!(super::workflow_sections("nope").is_none());
    }

    #[test]
    fn valid_source_has_no_diagnostics() {
        let result = check_source("let x: int <- 42;");
        assert!(result.ok, "{:?}", result.diagnostics);
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn type_mismatch_is_reported_with_a_t_code() {
        let result = check_source("let x: int <- \"oops\";");
        assert!(!result.ok);
        assert_eq!(result.diagnostics.len(), 1);
        assert!(
            result.diagnostics[0].code.starts_with('T'),
            "{:?}",
            result.diagnostics[0]
        );
    }

    #[test]
    fn forgotten_semicolon_is_reported_with_an_s_code() {
        let result = check_source("let value <- 5");
        assert!(!result.ok);
        assert_eq!(result.diagnostics.len(), 1);
        assert!(
            result.diagnostics[0].code.starts_with('S'),
            "{:?}",
            result.diagnostics[0]
        );
    }

    /// `data/std.R` is a vendored copy (see [`super::STD_R`]'s doc comment for
    /// why it can't be `include_str!`'d straight from `typr-cli`). This only
    /// catches drift when run from a full checkout — `cargo test --workspace`
    /// in CI, not an isolated `cargo publish` verification build.
    #[test]
    fn vendored_std_r_matches_typr_cli() {
        let canonical = concat!(env!("CARGO_MANIFEST_DIR"), "/../typr-cli/configs/src/std.R");
        let canonical = std::fs::read_to_string(canonical).expect("read typr-cli's configs/src/std.R");
        assert_eq!(
            super::STD_R,
            canonical,
            "crates/typr-mcp/data/std.R is out of sync with crates/typr-cli/configs/src/std.R — re-run `cp crates/typr-cli/configs/src/std.R crates/typr-mcp/data/std.R`"
        );
    }

    #[test]
    fn valid_source_transpiles_to_r_with_std_lib_inlined() {
        let result = build_source("let x: int <- 42;");
        assert!(result.ok, "{:?}", result.diagnostics);
        assert!(result.diagnostics.is_empty());
        assert!(result.r_code.contains("42L"), "{}", result.r_code);
        assert!(result.r_code.contains("# === TypR Standard Library ==="));
    }

    #[test]
    fn schema_exports_refinements_and_annotations() {
        let result = schema_source("#! gen qte: poisson(lambda = 3)\ntype Vente <- list { qte: int & (> 0) };");
        assert!(result.ok);
        let schema = result.schema.expect("a schema");
        let vente = &schema["types"]["Vente"];
        assert_eq!(vente["fields"]["qte"]["refine"]["value"]["lo"], 0);
        assert_eq!(vente["meta"]["gen"][0], "qte: poisson(lambda = 3)");
    }

    #[test]
    fn schema_warns_about_annotations_and_still_exports() {
        let result = schema_source("#! gen qty: poisson(3)\ntype Vente <- list { qte: int };");
        assert!(result.ok);
        assert!(result.schema.is_some());
        assert_eq!(result.warnings.len(), 1);
        assert_eq!(result.warnings[0].code, "T059");
    }

    #[test]
    fn schema_returns_diagnostics_instead_of_a_partial_export() {
        let result = schema_source("let a: int <- \"x\";");
        assert!(!result.ok);
        assert!(result.schema.is_none());
        assert!(!result.diagnostics.is_empty());
    }

    #[test]
    fn build_still_returns_r_code_on_type_error() {
        let result = build_source("let x: int <- \"oops\";");
        assert!(!result.ok);
        assert_eq!(result.diagnostics.len(), 1);
        assert!(!result.r_code.is_empty());
    }

    #[test]
    fn build_returns_empty_r_code_on_syntax_error() {
        let result = build_source("let value <- 5");
        assert!(!result.ok);
        assert_eq!(result.diagnostics.len(), 1);
        assert!(result.r_code.is_empty());
    }

    #[test]
    fn syntax_resources_lists_all_nine_resources() {
        let uris: Vec<String> = syntax_resources().into_iter().map(|r| r.uri).collect();
        assert_eq!(
            uris,
            vec![
                LEXICON_URI,
                OPERATORS_URI,
                STDLIB_URI,
                PITFALLS_URI,
                ESCAPE_HATCHES_URI,
                CHEATSHEET_URI,
                RELEASE_NOTES_URI,
                super::WORKFLOW_URI,
                DOCS_INDEX_URI,
            ]
        );
    }

    #[test]
    fn read_syntax_resource_returns_the_lexicon_table() {
        let result = read_syntax_resource(LEXICON_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("Kind sigils"), "{text}");
        assert!(text.contains("`#N` | Number | `#`"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_the_operators_table() {
        let result = read_syntax_resource(OPERATORS_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("Precedence"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_the_stdlib_digest() {
        let result = read_syntax_resource(STDLIB_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("Standard Library"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_the_pitfalls_page() {
        let result = read_syntax_resource(PITFALLS_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("Known Pitfalls"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_the_escape_hatches_page() {
        let result = read_syntax_resource(ESCAPE_HATCHES_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("Escape Hatches"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_the_cheatsheet_page() {
        let result = read_syntax_resource(CHEATSHEET_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("TypR"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_the_docs_index() {
        let result = read_syntax_resource(DOCS_INDEX_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("Documentation Index"), "{text}");
    }

    #[test]
    fn read_syntax_resource_returns_release_notes() {
        let result = read_syntax_resource(RELEASE_NOTES_URI).unwrap();
        let ResourceContents::TextResourceContents { text, .. } = &result.contents[0] else {
            panic!("expected text contents");
        };
        assert!(text.contains("RFC 0033"), "{text}");
    }

    #[test]
    fn server_instructions_point_at_release_notes() {
        assert!(
            SERVER_INSTRUCTIONS.contains("typr://release-notes"),
            "{SERVER_INSTRUCTIONS}"
        );
    }

    #[test]
    fn parse_docs_index_skips_header_and_separator_rows() {
        let pages = parse_docs_index();
        assert!(pages.len() > 30, "expected ~39 pages, got {}", pages.len());
        assert!(pages.iter().all(|p| !p.title.is_empty() && !p.url.is_empty()));
        assert!(pages.iter().all(|p| p.title != "Title" && p.title != "---"));
    }

    #[test]
    fn parse_docs_index_every_url_is_a_docs_site_link() {
        for page in parse_docs_index() {
            assert!(
                page.url
                    .starts_with("https://we-data-ch.github.io/typr.github.io/docs/"),
                "{}: {}",
                page.title,
                page.url
            );
        }
    }

    #[test]
    fn docs_search_finds_the_dplyr_howto_by_keyword() {
        let result = search_docs("dplyr");
        assert!(!result.matches.is_empty());
        assert!(
            result.matches[0].url.contains("use-dplyr-tidyr"),
            "{:?}",
            result.matches
        );
    }

    #[test]
    fn docs_search_finds_the_data_description_pages() {
        for (query, page) in [
            ("refinement", "reference/refinements"),
            ("schema", "reference/schema"),
            ("annotations", "reference/schema"),
            ("data validate", "howto/describe-data"),
        ] {
            let result = search_docs(query);
            assert!(
                result.matches.iter().any(|m| m.url.ends_with(page)),
                "`{query}` should find {page}: {:?}",
                result.matches
            );
        }
    }

    #[test]
    fn lexicon_and_cheatsheet_describe_refinements() {
        for page in [super::LEXICON_MD, super::CHEATSHEET_MD] {
            assert!(page.contains("(> 0)"), "{page}");
            assert!(page.contains("length(> 0)"), "{page}");
        }
    }

    #[test]
    fn docs_search_is_case_insensitive() {
        let result = search_docs("DPLYR");
        assert!(!result.matches.is_empty());
    }

    #[test]
    fn docs_search_ranks_title_matches_above_description_only_matches() {
        // "Interfaces & Structural Validation" matches in the title; several
        // other pages only mention "interface" in passing in their description.
        let result = search_docs("interfaces");
        assert!(!result.matches.is_empty());
        assert_eq!(result.matches[0].title, "Interfaces & Structural Validation");
    }

    #[test]
    fn docs_search_caps_results_at_eight() {
        // A single common word ("the" doesn't appear in titles/descriptions by
        // design, so use one that's broad but real: "type" shows up across
        // most of the reference and philosophy sections).
        let result = search_docs("type");
        assert!(result.matches.len() <= 8, "{:?}", result.matches);
    }

    #[test]
    fn docs_search_returns_no_matches_for_a_nonsense_query() {
        let result = search_docs("xyzzy_not_a_real_word_plugh");
        assert!(result.matches.is_empty());
    }

    #[test]
    fn read_syntax_resource_rejects_unknown_uri() {
        assert!(read_syntax_resource("typr://nope").is_err());
    }

    /// Every curated `explain` entry's `bad` example must reproduce exactly
    /// the code it's filed under, and `good` must type-check cleanly — an
    /// entry that drifts from the real compiler is worse than no entry.
    #[test]
    fn explain_entries_are_verified_against_the_compiler() {
        for entry in explain::ENTRIES {
            let bad = check_source(entry.bad);
            let is_warning = !bad.warnings.is_empty();
            assert!(
                bad.ok == is_warning,
                "{}: `bad` example unexpectedly type-checks:\n{}",
                entry.code,
                entry.bad
            );
            assert!(
                bad.diagnostics
                    .iter()
                    .chain(&bad.warnings)
                    .any(|d| d.code == entry.code),
                "{}: `bad` example produced {:?}, expected a {} diagnostic:\n{}",
                entry.code,
                bad.diagnostics,
                entry.code,
                entry.bad
            );

            let good = check_source(entry.good);
            assert!(
                good.ok && good.warnings.is_empty(),
                "{}: `good` example doesn't type-check: {:?}\n{}",
                entry.code,
                good.diagnostics,
                entry.good
            );
        }
    }

    #[test]
    fn explain_known_code_returns_the_curated_entry() {
        let result = explain_code("T001");
        assert!(result.found);
        assert_eq!(result.code, "T001");
        assert!(result.bad_example.is_some());
        assert!(result.good_example.is_some());
    }

    #[test]
    fn explain_is_case_insensitive() {
        assert!(explain_code("t001").found);
    }

    #[test]
    fn explain_unknown_code_reports_not_found() {
        let result = explain_code("T999");
        assert!(!result.found);
        assert!(result.explanation.is_none());
    }

    #[test]
    fn malformed_function_signature_is_reported_not_panicked() {
        let result = check_source("let f <- fn(a): int { a };");
        assert!(!result.ok);
        assert!(!result.diagnostics.is_empty());
    }

    /// `fn(...)` with neither `:` nor `->` before the body panics deep in the
    /// parser (`elements.rs`) with a raw string, not a `SyntaxError` — the
    /// S000 fallback in `panic_payload_diagnostic` is what stands between
    /// that and a crashed MCP server.
    #[test]
    fn panicking_parse_path_is_caught_not_propagated() {
        let previous_hook = std::panic::take_hook();
        std::panic::set_hook(Box::new(|_| {}));
        let result = check_source("let f <- fn(a: int) { a };");
        std::panic::set_hook(previous_hook);

        assert!(!result.ok);
        assert_eq!(result.diagnostics.len(), 1);
        assert_eq!(result.diagnostics[0].code, "S000");
    }
}
