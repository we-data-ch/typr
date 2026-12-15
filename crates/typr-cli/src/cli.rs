//! Command-line interface for TypR
//!
//! Provides the main CLI commands:
//! - `typr init`: Install the R packages TypR needs (devtools, roxygen2, testthat)
//! - `typr new <name>`: Create a new TypR project
//! - `typr check [file]`: Type-check a file or project
//! - `typr build [file]`: Transpile to R
//! - `typr run [file]`: Build and execute
//! - `typr test`: Run tests
//! - `typr repl`: Start interactive REPL
//! - `typr lsp`: Start Language Server Protocol server

use crate::project::{
    build_file, build_project, check_file, check_project, clean, cran, debug_file, document, generate_spg, ir_file,
    load, new, pkg_install, pkg_uninstall, pkgdown, run_file, run_file_keep_R_files, run_in_project, rust_build,
    schema_file, test, use_package, DebugOptions,
};
use crate::repl;
use crate::standard_library::{standard_library, standard_library_doc};
use crate::tutor;
use clap::{Parser, Subcommand};
use std::path::PathBuf;
use typr_core::components::context::config::Target as BuildTarget;

#[derive(Parser)]
#[command(author, version, about, long_about = None)]
struct Cli {
    #[arg(value_name = "FILE")]
    file: Option<PathBuf>,

    #[arg(short, long, value_name = "TARGET", default_value = "r")]
    target: Option<String>,

    #[command(subcommand)]
    command: Option<Commands>,
}

#[derive(Subcommand, Debug)]
enum Commands {
    /// Type-check a file, or the whole project when none is given, without
    /// emitting R. The command you run most often while editing.
    Check {
        #[arg(value_name = "FILE")]
        file: Option<PathBuf>,
        /// Check availability on one target only (`r`, `rust`) instead of every
        /// target `typr.toml [project] targets` declares.
        #[arg(long, value_name = "TARGET")]
        target: Option<String>,
    },
    /// Transpile TypR to R (or to another target) — the core build step. With
    /// no file, builds the project's `TypR/main.ty`.
    Build {
        #[arg(value_name = "FILE")]
        file: Option<PathBuf>,
        /// Compare generated R/ files with the normal build output without writing.
        #[arg(long)]
        check: bool,
        /// Test build: expose `@testable` private members as `M$.test_<name>`.
        #[arg(long)]
        test: bool,
        /// Disable the incremental-build cache (.typr_cache) and force a full rebuild.
        #[arg(long)]
        no_incremental: bool,
        /// Emit runtime type-boundary assertions (typr_assert_type) in the generated R.
        /// Test-only oracle, never a production mode (soundness_transpilation.md Phase A).
        #[arg(long)]
        checked: bool,
        /// Escalate the base-R/S4 name-collision lint's warnings to build-failing
        /// errors (soundness_transpilation.md Phase C).
        #[arg(long)]
        strict: bool,
        /// Also generate `typr_edge.R`: an `edge_<Type>(invalid = FALSE)` function
        /// per record and data frame type, returning its edge cases. Once the
        /// file exists, later builds keep it up to date.
        #[arg(long)]
        edge: bool,
        /// Write only the project's types (constructors, validators, coercers,
        /// registry) to one self-contained file, `R/typr_types.R` unless
        /// `typr.toml [contracts] output` says otherwise. The default for a
        /// project with no DESCRIPTION.
        #[arg(long)]
        contracts: bool,
        /// Target to build for (`r`, `rust`). Default: the first of `typr.toml [project] targets`.
        #[arg(long, value_name = "TARGET")]
        target: Option<String>,
        /// Packaging of the `rust` target: `bin` (default), `lib`, `wasm`, `extendr`.
        /// Default: `[rust] platform` in `typr.toml`.
        #[arg(long, value_name = "PLATFORM")]
        platform: Option<String>,
    },
    /// Build then execute the program with Rscript. With no file, runs the
    /// project's `TypR/main.ty`.
    Run {
        #[arg(value_name = "FILE")]
        file: Option<PathBuf>,
        /// Profile R execution with Rprof and print a summary.
        #[arg(long)]
        profile: bool,
        /// Emit runtime type-boundary assertions (typr_assert_type) in the generated R.
        /// Test-only oracle, never a production mode (soundness_transpilation.md Phase A).
        #[arg(long)]
        checked: bool,
        /// Escalate the base-R/S4 name-collision lint's warnings to build-failing
        /// errors (soundness_transpilation.md Phase C).
        #[arg(long)]
        strict: bool,
        /// Target to run (`r`, `rust`). Default: the first of `typr.toml [project] targets`.
        #[arg(long, value_name = "TARGET")]
        target: Option<String>,
        /// Packaging of the `rust` target: `bin` (default), `lib`, `wasm`, `extendr`.
        /// Default: `[rust] platform` in `typr.toml`.
        #[arg(long, value_name = "PLATFORM")]
        platform: Option<String>,
    },
    /// Build in test mode, then run the testthat suite through devtools.
    Test {
        /// Profile R execution with Rprof and print a summary.
        #[arg(long)]
        profile: bool,
    },
    /// Start an interactive REPL with syntax highlighting.
    Repl,
    /// Create a new TypR/R package project, with a uvr environment by default.
    New {
        name: String,
        /// Do not set up a uvr environment (`uvr.toml`, `.uvr/library`).
        #[arg(long)]
        no_uvr: bool,
    },
    /// Install the R packages TypR needs (devtools, roxygen2, testthat).
    Init,
    /// Install R when it is missing, using rig in user mode (no administrator
    /// rights). Asks before downloading anything; `--yes` skips the question.
    SetupR {
        /// A rig version spec: `release`, `oldrel`, `4.4`, `4.4.3`.
        #[arg(long, value_name = "SPEC")]
        version: Option<String>,
        /// Do not ask for confirmation (CI).
        #[arg(long, short)]
        yes: bool,
        /// Report only; exit 1 if R is missing or does not match `--version`.
        #[arg(long)]
        check: bool,
    },
    /// Replace this `typr` with a release published on GitHub (the latest stable
    /// by default), after checking its SHA-256 against the release's
    /// `checksums.txt`. Asks first; refuses a binary installed by Cargo,
    /// Homebrew, Scoop, mise, asdf or Docker. Exit codes: 0 up to date or
    /// upgraded, 1 update available (`--check`), 2 failed.
    Upgrade {
        /// Install nothing; exit 1 when an update is available.
        #[arg(long)]
        check: bool,
        /// Resolve the release and print the plan, without downloading it.
        #[arg(long)]
        dry_run: bool,
        /// Install this exact tag (`v0.6.3` or `0.6.3`), older ones included.
        #[arg(long, value_name = "TAG")]
        version: Option<String>,
        /// Release channel: `stable` or `beta` (latest prerelease).
        #[arg(long, value_name = "CHANNEL", default_value = "stable", value_parser = ["stable", "beta"])]
        channel: String,
        /// Do not ask for confirmation (CI).
        #[arg(long, short)]
        yes: bool,
        /// Replace the binary even if a package manager or a `target/` build owns it.
        #[arg(long)]
        force: bool,
    },
    /// Install or uninstall the project's R dependencies.
    Pkg {
        #[command(subcommand)]
        pkg_command: PkgCommands,
    },
    /// Add an R package as a dependency and resolve its external type
    /// definition into `typr.lock` when one is available.
    Use { package_name: String },
    /// List every Type Definition the `we-data-ch/registry` index has for a
    /// package, ranked exactly as `typr types add`/`typr use` would pick
    /// among them (registry.md §8.3, §13 J3) — a survey of the alternatives,
    /// not a selection. Never fails a build: an unreachable registry or an
    /// unlisted package are reported, not treated as errors.
    Search { package: String },
    /// Generate a `.ty` type definition for an *installed* R package by
    /// introspecting its exports (arity, argument names, presence of `...`),
    /// entirely at `#! tier: T3` — see `typR/registry.md` §6. Never fails a
    /// build: a generated definition types every parameter and return value
    /// as `Any`.
    GenTypes {
        package: String,
        /// Directory to write `<package>.generated.ty` into (default: `ty/`).
        #[arg(long, short, value_name = "DIR")]
        out: Option<PathBuf>,
    },
    /// Resolve, cache, and vendor external Type Definitions for R packages —
    /// see `typR/registry.md` §7 and `rfcs/0031-external-type-definitions.md`.
    Types {
        #[command(subcommand)]
        types_command: TypesCommands,
    },
    /// Remove build artifacts and the `.typr_cache` directory.
    Clean,
    /// Generate .Rd documentation from the typed sources via SPG.
    Document,
    /// Build documentation (.Rd via SPG) then generate a pkgdown website.
    Pkgdown,
    /// Load the package into R with `devtools::load_all`.
    Load,
    /// Run CRAN-style package checks (`devtools::check`).
    Cran,
    /// Inspect the compilation pipeline stage by stage: the AST, the typed
    /// context, the generated R, or the file layout (pass flags to narrow it).
    Debug {
        #[arg(value_name = "FILE")]
        file: PathBuf,
        #[arg(short, long)]
        ast: bool,
        #[arg(short = 'y', long)]
        types: bool,
        #[arg(short, long)]
        r: bool,
        #[arg(short, long)]
        json: bool,
        #[arg(short, long)]
        files: bool,
    },
    /// Print the typed intermediate representation of a file (rfcs/0032-compilation-targets.md,
    /// Step 2): what a non-R backend reads. A debugging aid, not a build step; the text form is
    /// not stable. Constructs with no portable meaning show up as `unsupported (...)`.
    Ir {
        #[arg(value_name = "FILE")]
        file: PathBuf,
    },
    /// Print the type declarations of a file as a versioned JSON schema: refinements, literal
    /// unions, nesting, `na`, and the `#!` annotations above each type. Reads no data.
    Schema {
        /// Defaults to the project's `TypR/main.ty`.
        #[arg(value_name = "FILE")]
        file: Option<PathBuf>,
        /// Output JSON, the default and only format for now.
        #[arg(long)]
        json: bool,
    },
    /// Emit the block-graph view of a file (`visualization_graph_v2.md`): the program broken
    /// into typed blocks with their ports, wires, and cross-block `Ref`/`HasType`/`TypePosition`
    /// relations — for code review and understanding, not for building. `typr graph diff` (see
    /// `typr graph diff --help`) compares two versions of a program instead of viewing one.
    Graph {
        #[command(subcommand)]
        graph_command: Option<GraphCommands>,
        #[arg(value_name = "FILE")]
        file: Option<PathBuf>,
        /// `json` (the full block map, spec §9) or `dot` (one level, rendered with Graphviz).
        #[arg(long, value_name = "FORMAT", default_value = "json")]
        format: String,
        /// Restrict the view to one block and its direct children (a `BlockKey` like
        /// `val:norm2`, printed by a previous `--format json` run). Required in practice for
        /// `--format dot` on anything but the top level; defaults to the whole program there.
        #[arg(long, value_name = "KEY")]
        focus: Option<String>,
        /// `deps` (top-level blocks + flattened `Ref` edges) or `types` (`TypeDecl`/`Interface`
        /// blocks + type relations).
        #[arg(long, value_name = "PROJECTION")]
        projection: Option<String>,
    },
    /// Generate a Semantic Package Graph (spg.json) from the current project.
    Spg {
        /// Output path (default: spg.json).
        #[arg(long, short, value_name = "FILE")]
        output: Option<PathBuf>,
    },
    /// Inspect or invalidate the R-name cache (.typr_cache/r_names.json), the
    /// table of which R functions are S3/S4-generic that `typr build` uses to
    /// decide whether shadowing a name needs a generated `.default` fallback.
    Cache {
        #[command(subcommand)]
        cache_command: CacheCommands,
    },
    /// Regenerate the standard library's .bin files from configs/std/*.ty
    /// (default, no subcommand); `typr std doc` instead emits its documented
    /// entities as an SPG-shaped JSON graph.
    Std {
        #[command(subcommand)]
        std_command: Option<StdCommands>,
    },
    /// Print the syntax manifest — the single source of truth for TypR's
    /// lexemes — or render an editor grammar from it.
    ///
    /// The grammars under `editors/` are generated, never hand-edited: keeping
    /// six hand-written copies in sync is what let `impl`/`trait`/`struct` (Rust
    /// keywords TypR has never had) get colored while `opaque`, `module`,
    /// `record` and the kind sigils got nothing.
    Syntax {
        /// Print the manifest as JSON. This is the default with no `--target`.
        #[arg(long)]
        json: bool,
        /// Render a grammar instead: `tmlanguage` (VSCode/Positron/Shiki/Monaco)
        /// or `vim` (Vim/Neovim).
        #[arg(long, value_name = "TARGET")]
        target: Option<String>,
        /// Write the rendered output here instead of stdout.
        #[arg(long, short, value_name = "FILE")]
        output: Option<PathBuf>,
        /// Regenerate every grammar in place, at its canonical path under `editors/`.
        #[arg(long)]
        write: bool,
        /// CI gate: exit 1 when a generated grammar on disk differs from what
        /// the manifest produces (hand-edited, or stale after a parser change).
        #[arg(long)]
        check: bool,
    },
    /// Reproducible bug catalog (see cases/ and cases/README.md).
    Case {
        #[command(subcommand)]
        case_command: CaseCommands,
    },
    /// Architecture decision log: browse, record and revise decisions (see decisions/README.md).
    Decision {
        #[command(subcommand)]
        decision_command: DecisionCommands,
    },
    /// The project ledger: spec, RFCs, decisions and cases tied together (rfcs/0037-project-ledger.md).
    Ledger {
        #[command(subcommand)]
        ledger_command: LedgerCommands,
    },
    /// Type-directed generative fuzzing (soundness_transpilation.md Phase B
    /// Stage 2): generate well-typed programs, run them under `--checked`
    /// through a real R execution, catalog genuine failures.
    Fuzz {
        #[command(subcommand)]
        fuzz_command: FuzzCommands,
    },
    /// Learn TypR step by step, like vimtutor: short lessons you complete in
    /// your editor, graded by the compiler, each one leading into the docs.
    ///
    /// `typr tutor` creates a `typr-tutor/` folder (or resumes it) and tells
    /// you which file to open. To learn with an AI assistant instead, connect
    /// it to `typr mcp` and use its `tutor` prompt: same lessons, same grading.
    Tutor {
        #[command(subcommand)]
        tutor_command: Option<TutorCommands>,
        /// The tutor workspace folder.
        #[arg(long, global = true, value_name = "DIR", default_value = "typr-tutor")]
        dir: PathBuf,
    },
    /// Start a Language Server Protocol server over stdio for editor integration.
    Lsp,
    /// Start an MCP server over stdio, exposing the compiler to AI agents
    /// (`check` and `build` tools — see crates/typr-mcp).
    Mcp,
}

#[derive(Subcommand, Debug)]
enum TypesCommands {
    /// Pin a definition for `<package>` (fetch, verify its manifest and
    /// capabilities, cache it by content digest, and record it in
    /// `typr.lock`).
    Add {
        /// The package this definition describes (e.g. `shiny`).
        package: String,
        /// `github:owner/repo[@rev]`. Omit to resolve one automatically: an
        /// explicit `typr.toml [types]` pin first, then a lookup in the
        /// `we-data-ch/registry` (registry.md §13 J3).
        repo: Option<String>,
    },
    /// Re-fetch and re-pin `typr.lock` for one package (or, with none given,
    /// every resolved definition).
    Update { package: Option<String> },
    /// What's resolved in `typr.lock`, with tier and provenance.
    List,
    /// Copy every resolved definition's `.ty` files into the project tree
    /// (default `ty/vendor/<pkg>/`), so the build stops depending on the
    /// network or the upstream repository's continued existence.
    Vendor {
        #[arg(long, short, value_name = "DIR")]
        out: Option<PathBuf>,
    },
    /// Run the mechanical checks of `typR/registry.md` §9 against a Type
    /// Definition repository: manifest/capabilities, `.ty` parsing/type-
    /// checking, `tests/smoke.ty`, exports and arity vs. `formals()` on the
    /// locally installed package, and the T1 "no unconstrained `...`"
    /// promotion gate. Exits 1 if any check fails (never on a `Skipped` one —
    /// registry.md D2/D5).
    Validate {
        /// The package this definition describes (e.g. `shiny`).
        package: String,
        /// `github:owner/repo[@rev]`. Omit to resolve one automatically, the
        /// same way `typr types add` does.
        repo: Option<String>,
    },
    /// Run `Validate`'s checks against *every* definition the
    /// `we-data-ch/registry` index lists, and report drift since the last run
    /// — registry.md §13 J4, "revalidation périodique des définitions déjà
    /// indexées (détection de dérive)". Meant to run centrally (a scheduled
    /// CI job in `we-data-ch/registry` itself), not per-project. Exits 1 only
    /// when something that was fine last run just broke (`--out`'s previous
    /// contents vs. now) — a long-standing, already-known failure doesn't
    /// keep failing the job forever.
    Revalidate {
        /// A local checkout of `we-data-ch/registry` to validate as-is (e.g.
        /// a CI job's own working tree). Omit to sync the same local mirror
        /// `typr search`/`typr types add` already use.
        #[arg(long, value_name = "PATH")]
        dir: Option<PathBuf>,
        /// Where the previous run's snapshot is read from and the new one is
        /// written to. Defaults to `<dir>/status/validation.json`.
        #[arg(long, short, value_name = "FILE")]
        out: Option<PathBuf>,
    },
    /// Open a pull request against the community registry adding or updating
    /// `packages/<package>.json` for this definition — "Add to Registry"
    /// from the CLI, no Store account needed. Runs the same checks as
    /// `Validate` first and refuses to submit anything that fails them.
    /// Needs the `gh` CLI, already authenticated (`gh auth login`): the PR
    /// is opened as you, from your own fork of the registry.
    Submit {
        /// The package this definition describes (e.g. `shiny`).
        package: String,
        /// `github:owner/repo[/subdir][@rev]`. Omit to use whatever this
        /// project already has pinned for `package` in `typr.lock` (i.e.
        /// after `typr types add`).
        repo: Option<String>,
        /// `owner/repo` of the registry to submit to.
        #[arg(long, value_name = "OWNER/REPO", default_value = crate::registry_submit::DEFAULT_REGISTRY_REPO)]
        registry: String,
    },
}

#[derive(Subcommand, Debug)]
enum GraphCommands {
    /// Diff the block graphs of two versions of a program, paired by `BlockKey`
    /// (`visualization_graph_v2.md` §12 étape 6): blocks added, removed, or modified
    /// (`type`/`interface`/`captures` changed). Both files are built through the same pipeline
    /// as `typr graph`, independently — they need not be related by git history.
    Diff {
        #[arg(value_name = "OLD_FILE")]
        old_file: PathBuf,
        #[arg(value_name = "NEW_FILE")]
        new_file: PathBuf,
        /// `text` (human-readable, default) or `json` (the machine contract).
        #[arg(long, value_name = "FORMAT", default_value = "text")]
        format: String,
    },
}

#[derive(Subcommand, Debug)]
enum CaseCommands {
    /// List the catalog (filterable by --status).
    List {
        #[arg(long)]
        status: Option<String>,
    },
    /// Replay cases: OPEN/READY (open), PASS/REGRESS (fixed). Exits 1 on REGRESS.
    Run {
        filter: Option<String>,
        #[arg(long)]
        status: Option<String>,
        /// Keep the temp sandboxes (print their path) for inspection.
        #[arg(long)]
        keep: bool,
    },
    /// Scaffold a new case from a real project + capture observed output.
    Add {
        slug: String,
        #[arg(long)]
        from: Option<String>,
        #[arg(long, default_value = "build")]
        cmd: String,
        /// parse|type|transpile|r-run. Use "r-run" with `--cmd run` to oracle on a real
        /// Rscript execution (rules target "@run") instead of the generated R text.
        #[arg(long, default_value = "transpile")]
        layer: String,
    },
    /// Snapshot the current TypR project into a `<slug>.case/` bundle (run from the project root).
    Snapshot { slug: Option<String> },
    /// Capture the current generated R as golden and flip status to `fixed`.
    Freeze { id: String },
    /// Show a case (case.toml + expect.md + expect.toml).
    Show { id: String },
}

#[derive(Subcommand, Debug)]
enum DecisionCommands {
    /// List decisions and the RFCs indexed from rfcs/. Filters combine.
    List {
        /// proposed|accepted|rejected|deprecated|superseded (RFCs: draft|accepted|...).
        #[arg(long)]
        status: Option<String>,
        #[arg(long)]
        tag: Option<String>,
        /// Only entries linking a document whose path contains this text.
        #[arg(long)]
        doc: Option<String>,
        /// Only entries whose title or text contains this, case-insensitively.
        #[arg(long)]
        grep: Option<String>,
        /// Leave out the RFCs indexed from rfcs/.
        #[arg(long)]
        no_rfcs: bool,
        #[arg(long)]
        json: bool,
    },
    /// Show one decision (`12`, `0012`) or RFC (`RFC-0028`, `RFC-rig`).
    Show {
        id: String,
        #[arg(long)]
        json: bool,
    },
    /// Record a new decision and print the file to fill in.
    Add {
        title: String,
        /// Repeatable.
        #[arg(long)]
        tag: Vec<String>,
        /// Linked document, relative to the repository root. Repeatable.
        #[arg(long)]
        doc: Vec<String>,
        #[arg(long, default_value = "proposed")]
        status: String,
        /// Who drafts it: `agent`. Without it the author is `human:` and `git config user.name`.
        #[arg(long, value_name = "WHO")]
        by: Option<String>,
    },
    /// Amend a decision that still stands: logs a dated note, optionally links documents.
    Revise {
        id: String,
        #[arg(long)]
        note: String,
        /// Linked document, relative to the repository root. Repeatable.
        #[arg(long)]
        doc: Vec<String>,
    },
    /// Change a decision's status and log it.
    Status {
        id: String,
        /// proposed|accepted|rejected|deprecated.
        status: String,
        #[arg(long)]
        note: Option<String>,
    },
    /// Reverse a decision: creates its replacement and links the two; the old text is kept.
    Supersede {
        id: String,
        /// Title of the new decision.
        title: String,
        /// Added to the tags inherited from the old decision. Repeatable.
        #[arg(long)]
        tag: Vec<String>,
        /// Added to the documents inherited from the old decision. Repeatable.
        #[arg(long)]
        doc: Vec<String>,
    },
    /// Validate the log: format, dead document links, supersede links. Exits 1 on any problem.
    Check,
}

#[derive(Subcommand, Debug)]
enum LedgerCommands {
    /// Create what the ledger needs and lacks (spec/witnesses/, the RFC template, the READMEs).
    Init,
    /// RFCs in flight, prose ratio, witnesses, open cases.
    Status {
        #[arg(long)]
        json: bool,
    },
    /// Replay the witnesses (spec/witnesses/): PASS, PENDING, READY, FAIL, MALFORMED. Exits 1 on
    /// FAIL or MALFORMED.
    Verdicts {
        /// Only the witnesses of this decision or RFC.
        #[arg(long)]
        id: Option<String>,
        /// Instead of replaying, list the `#@expect` lines that changed since this revision:
        /// the "verdict changes" table of a gate-1 packet.
        #[arg(long, value_name = "REV")]
        against: Option<String>,
        /// Replay with another `typr` binary (the last release, say) and list the verdicts
        /// that differ. Only compiles/rejects is compared: older releases print no codes.
        #[arg(long, value_name = "PATH")]
        compiler: Option<PathBuf>,
        #[arg(long)]
        json: bool,
    },
    /// Rewrite spec.lock. For a human, at gate 1, once the decision or RFC is accepted.
    Lock {
        /// The accepted decision(s) or RFC(s) that authorize the change. Repeatable.
        #[arg(long, value_name = "ID", required = true)]
        by: Vec<String>,
    },
    /// The link checker for CI (gate 2): decisions, lock, witnesses. Exits 1 on any error.
    Check {
        /// Also run `git verify-commit` on the last commit that touched spec.lock.
        #[arg(long)]
        verify: bool,
    },
}

#[derive(Subcommand, Debug)]
enum TutorCommands {
    /// Grade a lesson file (default: the first lesson not passed yet).
    Check { lesson: Option<usize> },
    /// Show the next hint for a lesson (default: the current one).
    Hint { lesson: Option<usize> },
    /// List the lessons and your progress.
    List,
    /// Restore a lesson file to its original content.
    Reset { lesson: usize },
    /// Print a reference solution for a lesson.
    Solution { lesson: usize },
}

#[derive(Subcommand, Debug)]
enum CacheCommands {
    /// Delete the cached table. The next build re-seeds it from the embedded
    /// base-R snapshot and re-introspects the project's packages.
    Clear,
    /// Re-introspect installed packages, discarding what was known about them
    /// first. Use after updating or reinstalling a package. With no argument,
    /// refreshes every package the cache learned beyond the base-R seed.
    Refresh {
        /// Packages to re-introspect.
        packages: Vec<String>,
    },
    /// Show what the cache knows about an R name, or a summary when no name
    /// is given.
    Show {
        /// The R function name to look up.
        name: Option<String>,
    },
}

#[derive(Subcommand, Debug)]
enum FuzzCommands {
    /// Generate N programs and build+run each under `--checked` via a real
    /// `typr run` subprocess (needs Rscript on PATH). Not part of `cargo
    /// test` — real wall-clock cost per iteration; run manually or nightly.
    Run {
        #[arg(default_value_t = 50)]
        n: u32,
        /// Base seed (program i uses seed+i). Defaults to a time-based seed
        /// so repeated runs explore different programs.
        #[arg(long)]
        seed: Option<u64>,
        #[arg(long, default_value_t = 4)]
        max_depth: u32,
        /// Keep every sandbox (not just failures), printing its path.
        #[arg(long)]
        keep: bool,
    },
    /// Generation-only production/coverage report — no R execution, no
    /// Rscript required.
    Stats {
        #[arg(default_value_t = 200)]
        n: u32,
        #[arg(long, default_value_t = 4)]
        max_depth: u32,
    },
    /// Promote a persisted failure (fuzz_failures/<hash>/) into cases/, via
    /// the same curated copy `typr case add --from` already does.
    Promote { hash: String },
}

#[derive(Subcommand, Debug)]
enum PkgCommands {
    Install {
        #[arg(value_name = "PACKAGE", num_args = 1..)]
        packages: Option<Vec<String>>,
    },
    Uninstall,
}

#[derive(Subcommand, Debug)]
enum StdCommands {
    /// Emit the standard library's documented entities as an SPG-shaped
    /// JSON graph (same `Spg`/`Node`/`Edge` shape as `typr spg`), to stdout
    /// by default.
    Doc {
        #[arg(long, short, value_name = "FILE")]
        output: Option<PathBuf>,
        /// Output format: `json` (default SPG graph) or `md` (compact
        /// markdown digest for MCP consumption, grouped by package).
        #[arg(long, default_value = "json")]
        format: String,
    },
}

/// The R packages a command calls into, which `r_deps::warn_if_missing`
/// checks at startup. Only commands that really run `devtools`, `roxygen2` or
/// `testthat` are listed: checking, running or building a single file never
/// does, so a standalone `.ty` file outside any R project gets no warning.
fn required_r_packages(command: &Option<Commands>) -> &'static [&'static str] {
    const PACKAGE_BUILD: &[&str] = &["devtools", "roxygen2"];
    const ALL: &[&str] = &crate::r_deps::REQUIRED_PACKAGES;
    match command {
        // `typr build --test file.ty` writes a testthat file for that one file.
        Some(Commands::Build {
            file: Some(_),
            test: true,
            ..
        }) => &["testthat"],
        // A project build runs `devtools::document` for NAMESPACE/Collate, except
        // `--check` (compares output, writes nothing) and a contracts build
        // (`--contracts`, or a project with no DESCRIPTION), which runs no R package.
        Some(Commands::Build {
            file: None,
            check: false,
            test,
            contracts,
            ..
        }) => {
            if *test || (!*contracts && std::path::Path::new("DESCRIPTION").is_file()) {
                PACKAGE_BUILD
            } else {
                &[]
            }
        }
        // `devtools::test()`, and `devtools::check()` which runs the tests too.
        Some(Commands::Test { .. }) | Some(Commands::Cran) => ALL,
        Some(Commands::Document) | Some(Commands::Pkgdown) => PACKAGE_BUILD,
        // `devtools::load_all` / `devtools::install_local`.
        Some(Commands::Load)
        | Some(Commands::Pkg {
            pkg_command: PkgCommands::Install { .. },
        }) => &["devtools"],
        _ => &[],
    }
}

/// Main entry point for the CLI
pub fn start() {
    let cli = Cli::parse();

    crate::r_deps::warn_if_missing(required_r_packages(&cli.command));

    // $ typr [path].ty
    if let Some(path) = cli.file {
        if cli.command.is_none() {
            run_file(&path);
            return;
        }
    }

    match cli.command {
        // $ typr run
        Some(Commands::Run {
            file,
            profile,
            checked,
            strict,
            target,
            platform,
        }) => match crate::project::build_target(file.as_deref(), target.as_deref()) {
            BuildTarget::Rust => rust_build(file.as_deref(), true, platform.as_deref()),
            _ => match file {
                Some(path) => run_file_keep_R_files(&path, profile, checked, strict),
                _ => run_in_project(profile, checked, strict),
            },
        },
        // $ typr build
        Some(Commands::Build {
            file,
            check,
            test,
            no_incremental,
            checked,
            strict,
            edge,
            contracts,
            target,
            platform,
        }) => match crate::project::build_target(file.as_deref(), target.as_deref()) {
            BuildTarget::Rust => rust_build(file.as_deref(), false, platform.as_deref()),
            _ => match file {
                Some(path) => build_file(&path, test, checked, strict, edge),
                _ if check => crate::project::build_project_check(no_incremental, checked, strict, edge, contracts),
                _ => build_project(test, no_incremental, checked, strict, edge, contracts),
            },
        },
        // $ typr check
        Some(Commands::Check { file, target }) => match file {
            Some(path) => check_file(&path, target.as_deref()),
            _ => check_project(target.as_deref()),
        },
        // $ typr ir
        Some(Commands::Ir { file }) => ir_file(&file),
        // $ typr schema
        Some(Commands::Schema { file, json: _ }) => schema_file(file.as_deref()),
        // $ typr test
        Some(Commands::Test { profile }) => test(profile),
        // $ typr new
        Some(Commands::New { name, no_uvr }) => new(&name, !no_uvr),
        // $ typr init
        Some(Commands::Init) => crate::r_deps::init(),

        // $ typr setup-r
        Some(Commands::SetupR { version, yes, check }) => {
            let code = crate::toolchain::setup::setup_r(&crate::toolchain::setup::Options { version, yes, check });
            if code != 0 {
                std::process::exit(code);
            }
        }
        // $ typr upgrade
        Some(Commands::Upgrade {
            check,
            dry_run,
            version,
            channel,
            yes,
            force,
        }) => {
            use crate::upgrade::{upgrade, Channel, Options};
            let channel = Channel::parse(&channel).unwrap_or(Channel::Stable);
            let code = upgrade(&Options {
                check,
                dry_run,
                version,
                channel,
                yes,
                force,
            });
            if code != 0 {
                std::process::exit(code);
            }
        }
        // $ typr graph diff
        Some(Commands::Graph {
            graph_command:
                Some(GraphCommands::Diff {
                    old_file,
                    new_file,
                    format,
                }),
            ..
        }) => crate::graph::graph_diff(&old_file, &new_file, &format),
        // $ typr graph [file]
        Some(Commands::Graph {
            graph_command: None,
            file: Some(file),
            format,
            focus,
            projection,
        }) => crate::graph::graph_file(&file, &format, focus.as_deref(), projection.as_deref()),
        // $ typr graph
        Some(Commands::Graph {
            graph_command: None,
            file: None,
            ..
        }) => {
            eprintln!("typr graph requires a FILE, or use `typr graph diff <old> <new>`");
            std::process::exit(1);
        }
        // $ typr debug
        Some(Commands::Debug {
            file,
            ast,
            types,
            r,
            json,
            files,
        }) => debug_file(
            &file,
            DebugOptions {
                show_ast: ast,
                show_types: types,
                show_r: r,
                write_json: json,
                show_files: files,
            },
        ),
        // $ typr pkg
        Some(Commands::Pkg { pkg_command }) => match pkg_command {
            PkgCommands::Install { packages } => pkg_install(packages.as_deref()),
            PkgCommands::Uninstall => pkg_uninstall(),
        },
        // $ typr case
        Some(Commands::Case { case_command }) => match case_command {
            CaseCommands::List { status } => crate::cases::list(status),
            CaseCommands::Run { filter, status, keep } => crate::cases::run(filter, status, keep),
            CaseCommands::Add { slug, from, cmd, layer } => crate::cases::add(&slug, from, &cmd, &layer),
            CaseCommands::Snapshot { slug } => crate::cases::snapshot(slug),
            CaseCommands::Freeze { id } => crate::cases::freeze(&id),
            CaseCommands::Show { id } => crate::cases::show(&id),
        },
        // $ typr fuzz
        Some(Commands::Fuzz { fuzz_command }) => match fuzz_command {
            FuzzCommands::Run {
                n,
                seed,
                max_depth,
                keep,
            } => crate::fuzz::run(n, seed, max_depth, keep),
            FuzzCommands::Stats { n, max_depth } => crate::fuzz::stats(n, max_depth),
            FuzzCommands::Promote { hash } => crate::fuzz::promote(&hash),
        },
        // $ typr document
        Some(Commands::Document) => document(),
        // $ typr pkgdown
        Some(Commands::Pkgdown) => pkgdown(),
        Some(Commands::Use { package_name }) => {
            use_package(&package_name);
            try_auto_resolve_type_definition(std::path::Path::new("."), &package_name);
        }
        // $ typr load
        Some(Commands::Load) => load(),
        // $ typr cran
        Some(Commands::Cran) => cran(),
        // $ typr std
        Some(Commands::Std { std_command }) => match std_command {
            None => standard_library(),
            Some(StdCommands::Doc { output, format }) => standard_library_doc(output, &format),
        },
        // $ typr clean
        Some(Commands::Clean) => clean(),
        // $ typr cache
        Some(Commands::Cache { cache_command }) => run_cache_command(cache_command),
        // $ typr lsp
        Some(Commands::Lsp) => {
            // Use a larger stack size (8MB) to avoid stack overflow
            // during deep recursive parsing/type-checking operations
            let rt = tokio::runtime::Builder::new_multi_thread()
                .thread_stack_size(8 * 1024 * 1024)
                .enable_all()
                .build()
                .unwrap();
            rt.block_on(typr_lsp::run_lsp());
        }
        // $ typr mcp
        Some(Commands::Mcp) => {
            // Same large-stack rationale as `Lsp`: type checking recurses.
            let rt = tokio::runtime::Builder::new_multi_thread()
                .thread_stack_size(8 * 1024 * 1024)
                .enable_all()
                .build()
                .unwrap();
            if let Err(e) = rt.block_on(typr_mcp::run_stdio()) {
                eprintln!("error: MCP server failed: {e}");
                std::process::exit(1);
            }
        }
        // $ typr rpl
        Some(Commands::Repl) => repl::start(),
        // $ typr tutor
        Some(Commands::Tutor { tutor_command, dir }) => {
            // Grading type-checks in process: same large-stack rationale as `Lsp`.
            std::thread::Builder::new()
                .stack_size(8 * 1024 * 1024)
                .spawn(move || match tutor_command {
                    None => tutor::start(&dir),
                    Some(TutorCommands::Check { lesson }) => tutor::check(&dir, lesson),
                    Some(TutorCommands::Hint { lesson }) => tutor::hint(&dir, lesson),
                    Some(TutorCommands::List) => tutor::list(&dir),
                    Some(TutorCommands::Reset { lesson }) => tutor::reset(&dir, lesson),
                    Some(TutorCommands::Solution { lesson }) => tutor::solution(lesson),
                })
                .unwrap()
                .join()
                .unwrap();
        }
        // $ typr decision
        Some(Commands::Decision { decision_command }) => match decision_command {
            DecisionCommands::List {
                status,
                tag,
                doc,
                grep,
                no_rfcs,
                json,
            } => crate::decisions::list(
                crate::decisions::ListFilter {
                    status,
                    tag,
                    doc,
                    grep,
                    no_rfcs,
                },
                json,
            ),
            DecisionCommands::Show { id, json } => crate::decisions::show(&id, json),
            DecisionCommands::Add {
                title,
                tag,
                doc,
                status,
                by,
            } => {
                if by.as_deref().is_some_and(|b| b != "agent") {
                    eprintln!("error: --by only takes `agent`; without it the author is `human:<git user.name>`");
                    std::process::exit(1);
                }
                crate::decisions::add(&title, tag, doc, &status, by.is_some())
            }
            DecisionCommands::Revise { id, note, doc } => crate::decisions::revise(&id, &note, doc),
            DecisionCommands::Status { id, status, note } => {
                crate::decisions::set_status(&id, &status, note.as_deref())
            }
            DecisionCommands::Supersede { id, title, tag, doc } => crate::decisions::supersede(&id, &title, tag, doc),
            DecisionCommands::Check => crate::decisions::check(),
        },
        // $ typr ledger
        Some(Commands::Ledger { ledger_command }) => match ledger_command {
            LedgerCommands::Init => crate::ledger::init(),
            LedgerCommands::Status { json } => run_with_big_stack(move || crate::ledger::status(json)),
            LedgerCommands::Verdicts {
                id,
                against,
                compiler,
                json,
            } => run_with_big_stack(move || crate::ledger::verdicts(id, against, compiler, json)),
            LedgerCommands::Lock { by } => crate::ledger::lock(by),
            LedgerCommands::Check { verify } => run_with_big_stack(move || crate::ledger::check(verify)),
        },
        // $ typr syntax
        Some(Commands::Syntax {
            json,
            target,
            output,
            write,
            check,
        }) => run_syntax_command(json, target, output, write, check),
        // $ typr spg
        Some(Commands::Spg { output }) => generate_spg(output),
        // $ typr gen-types
        Some(Commands::GenTypes { package, out }) => crate::gen_types::run(&package, out),
        // $ typr types
        Some(Commands::Types { types_command }) => run_types_command(types_command),
        // $ typr search
        Some(Commands::Search { package }) => run_search_command(&package),
        _ => {
            println!("Please specify a subcommand or file to execute");
            std::process::exit(1);
        }
    }
}

/// Witnesses are type-checked in process, and type checking recurses: same large-stack
/// rationale as `Lsp`. `exit` inside `f` ends the process, as everywhere else in this CLI.
fn run_with_big_stack<F: FnOnce() + Send + 'static>(f: F) {
    std::thread::Builder::new()
        .stack_size(8 * 1024 * 1024)
        .spawn(f)
        .unwrap()
        .join()
        .unwrap();
}

/// `typr syntax [--json] [--target tmlanguage] [--write|--check]`
fn run_syntax_command(json: bool, target: Option<String>, output: Option<PathBuf>, write: bool, check: bool) {
    use crate::syntax::Target;

    if json && target.is_some() {
        eprintln!("error: `--json` prints the manifest; drop it to render a `--target` grammar.");
        std::process::exit(1);
    }
    let target = match target.as_deref().map(Target::parse) {
        Some(Ok(t)) => Some(t),
        Some(Err(msg)) => {
            eprintln!("error: {msg}");
            std::process::exit(1);
        }
        None => None,
    };
    crate::syntax::run(target, output, write, check);
}

/// `typr cache <clear|refresh|show>` — maintenance for the R-name cache.
///
/// The cache is not something a build ever needs the user to touch: it fills
/// itself in and `typr clean` removes it with the rest of `.typr_cache`. These
/// commands exist for the one case it cannot detect on its own — a package
/// that changed on disk since it was introspected.
fn run_cache_command(command: CacheCommands) {
    use crate::r_name_cache::RNameCache;
    let root = std::path::Path::new(".");

    match command {
        CacheCommands::Clear => match RNameCache::clear(root) {
            Ok(()) => println!("R-name cache cleared ({}).", RNameCache::path(root).display()),
            Err(e) => {
                eprintln!("error: could not clear the R-name cache: {e}");
                std::process::exit(1);
            }
        },
        CacheCommands::Refresh { packages } => {
            let mut cache = RNameCache::load(root);
            let notes = cache.refresh(&packages);
            for note in &notes {
                eprintln!("\x1b[33mwarning\x1b[0m: {note}");
            }
            if let Err(e) = cache.save(root) {
                eprintln!("error: could not write the R-name cache: {e}");
                std::process::exit(1);
            }
            if packages.is_empty() {
                println!("R-name cache refreshed ({} names known).", cache.names.len());
            } else {
                println!(
                    "R-name cache refreshed for {} ({} names known).",
                    packages.join(", "),
                    cache.names.len()
                );
            }
        }
        CacheCommands::Show { name: None } => {
            let cache = RNameCache::load(root);
            println!("file:       {}", RNameCache::path(root).display());
            println!("R version:  {}", cache.r_version);
            println!("names:      {}", cache.names.len());
            println!("S4 classes: {}", cache.s4_classes.len());
            println!(
                "packages:   {}",
                cache.packages.iter().cloned().collect::<Vec<_>>().join(", ")
            );
            if !cache.failed_packages.is_empty() {
                println!(
                    "not loadable: {}",
                    cache.failed_packages.iter().cloned().collect::<Vec<_>>().join(", ")
                );
            }
        }
        CacheCommands::Show { name: Some(name) } => {
            let cache = RNameCache::load(root);
            match cache.lookup(&name) {
                None => {
                    println!("`{name}` is not known to the R-name cache.");
                    println!(
                        "  → typr would emit a bare `UseMethod` stub for it and generate no \
                         `.default` fallback."
                    );
                }
                Some(entry) => {
                    println!("`{name}` (package `{}`)", entry.pkg);
                    println!("  S3 generic:  {}", entry.s3_generic);
                    println!("  S4 generic:  {}", entry.s4_generic);
                    println!("  has default: {}", entry.has_default);
                    if crate::r_name_lint::is_internal_generic_primitive(&name) {
                        println!("  → typr emits no stub: the primitive dispatches internally.");
                    } else if entry.needs_generated_default() {
                        println!(
                            "  → typr generates `{name}.default <- function(...) {}::{name}(...)` \
                             so its stub does not strand the original.",
                            entry.pkg
                        );
                    } else if entry.s3_generic && !entry.s4_generic && !entry.has_default {
                        println!(
                            "  → typr generates a `{name}.default` that calls the default method \
                             registered in `{}` (it is not exported).",
                            entry.pkg
                        );
                    } else {
                        println!("  → nothing to generate: the name already dispatches.");
                    }
                }
            }
        }
    }
}

/// `typr types <add|update|list|vendor|validate|revalidate>` — see
/// `typR/registry.md` §7, §9, §13 J4 and `rfcs/0031-external-type-definitions.md`.
fn run_types_command(command: TypesCommands) {
    use crate::type_registry;

    let root = std::path::Path::new(".");

    match command {
        TypesCommands::Add { package, repo } => {
            let spec = match repo {
                Some(spec) => spec,
                None => match type_registry::resolve_spec_for_package(root, &package) {
                    Some(spec) => spec,
                    None => {
                        eprintln!(
                            "error: no definition found for `{package}` — no `typr.toml [types]` pin \
                             and nothing in the registry; pass an explicit `github:owner/repo[@rev]`"
                        );
                        std::process::exit(1);
                    }
                },
            };
            run_types_add(root, &package, &spec);
        }
        TypesCommands::Update { package } => match type_registry::update(root, package.as_deref()) {
            Ok(updated) if updated.is_empty() => println!("nothing to update — typr.lock is empty."),
            Ok(updated) => {
                for locked in updated {
                    println!(
                        "{} — {} {} (tier {}, rev {})",
                        locked.package,
                        locked.repository,
                        locked.version,
                        locked.tier,
                        &locked.rev[..locked.rev.len().min(12)]
                    );
                }
            }
            Err(e) => {
                eprintln!("error: {e}");
                std::process::exit(1);
            }
        },
        TypesCommands::List => {
            let definitions = type_registry::list(root);
            if definitions.is_empty() {
                println!("nothing resolved — see `typr types add`.");
            }
            for def in definitions {
                println!(
                    "{:<12} {:<32} {:<10} tier {:<3} rev {}",
                    def.package,
                    def.repository,
                    def.version,
                    def.tier,
                    &def.rev[..def.rev.len().min(12)]
                );
            }
        }
        TypesCommands::Vendor { out } => match type_registry::vendor(root, out.as_deref()) {
            Ok(written) => println!("vendored {} file(s).", written.len()),
            Err(e) => {
                eprintln!("error: {e}");
                std::process::exit(1);
            }
        },
        TypesCommands::Validate { package, repo } => {
            let spec = match repo {
                Some(spec) => spec,
                None => match type_registry::resolve_spec_for_package(root, &package) {
                    Some(spec) => spec,
                    None => {
                        eprintln!(
                            "error: no definition found for `{package}` — no `typr.toml [types]` pin \
                             and nothing in the registry; pass an explicit `github:owner/repo[@rev]`"
                        );
                        std::process::exit(1);
                    }
                },
            };
            let report = crate::registry_validate::validate(&package, &spec);
            print!("{}", report.render());
            if !report.ok() {
                std::process::exit(1);
            }
        }
        TypesCommands::Submit {
            package,
            repo,
            registry,
        } => {
            use crate::registry_submit::{self, SubmitOutcome};
            match registry_submit::submit(root, &package, repo.as_deref(), &registry) {
                Ok(SubmitOutcome::Opened(pr_url)) => println!("opened {pr_url}"),
                Ok(SubmitOutcome::AlreadyUpToDate) => {
                    println!("`{package}` is already indexed identically in {registry} — nothing to submit.")
                }
                Err(e) => {
                    eprintln!("error: {e}");
                    std::process::exit(1);
                }
            }
        }
        TypesCommands::Revalidate { dir, out } => {
            use crate::registry_revalidate;
            match registry_revalidate::revalidate(dir.as_deref(), out.as_deref()) {
                Ok((snapshots, drift, out_path)) => {
                    print!("{}", registry_revalidate::render(&snapshots, &drift));
                    println!("\nwrote {}", out_path.display());
                    if !drift.newly_failing.is_empty() {
                        std::process::exit(1);
                    }
                }
                Err(e) => {
                    eprintln!("error: {e}");
                    std::process::exit(1);
                }
            }
        }
    }
}

/// `typr search <pkg>` — survey what `we-data-ch/registry` has for `pkg`,
/// ranked exactly as `typr types add`/`typr use` would pick among them
/// (registry.md §8.3, §13 J3's `typr search` item).
fn run_search_command(package: &str) {
    use crate::type_registry;

    match type_registry::search(package) {
        Ok(entries) if entries.is_empty() => {
            println!("no definitions found for `{package}` in the registry.");
        }
        Ok(entries) => {
            for entry in entries {
                let repo = match entry.rev.as_deref() {
                    Some(rev) if !rev.is_empty() => format!("github:{}@{}", entry.repository, rev),
                    _ => format!("github:{}", entry.repository),
                };
                println!("{repo:<48} tier {:<3} {}", entry.tier, entry.source);
            }
        }
        Err(e) => {
            eprintln!("error: could not reach the registry: {e}");
            std::process::exit(1);
        }
    }
}

/// Shared by `run_types_command`'s `Add` arm and `try_auto_resolve_type_definition`
/// — fetch, cache, and lock a resolved spec for `package`, printing the same
/// confirmation line either way.
fn run_types_add(root: &std::path::Path, package: &str, spec: &str) {
    use crate::type_registry;
    match type_registry::add(root, package, spec) {
        Ok(locked) => println!(
            "{} — {} {} (tier {}, rev {}) → typr.lock",
            locked.package,
            locked.repository,
            locked.version,
            locked.tier,
            &locked.rev[..locked.rev.len().min(12)]
        ),
        Err(e) => {
            eprintln!("error: {e}");
            std::process::exit(1);
        }
    }
}

/// After `typr use <pkg>` adds the R dependency, best-effort resolve and pin
/// a type definition too — the remaining steps of registry.md §7.3's flow,
/// now that J3 gives them something to search (`we-data-ch/registry`).
/// Unlike `run_types_add`, this never exits the process: the R dependency was
/// just added successfully, and a definition lookup finding nothing (or
/// failing to fetch) must not turn that into a command failure — D2 again,
/// one level up: a missing or unusable type signal only ever leaves the
/// package untyped, it never blocks anything else `typr use` already did.
fn try_auto_resolve_type_definition(root: &std::path::Path, package: &str) {
    use crate::type_registry;
    let Some(spec) = type_registry::resolve_spec_for_package(root, package) else {
        return;
    };
    match type_registry::add(root, package, &spec) {
        Ok(locked) => println!(
            "found a type definition for `{}`: {} {} (tier {}) → typr.lock",
            locked.package, locked.repository, locked.version, locked.tier
        ),
        Err(e) => eprintln!("warning: found a type definition for `{package}` but could not resolve it ({e})"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn packages(args: &[&str]) -> &'static [&'static str] {
        let cli = Cli::try_parse_from(std::iter::once("typr").chain(args.iter().copied())).unwrap();
        required_r_packages(&cli.command)
    }

    #[test]
    fn standalone_file_commands_need_no_r_package() {
        assert!(packages(&["check", "app.ty"]).is_empty());
        assert!(packages(&["check"]).is_empty());
        assert!(packages(&["run", "app.ty"]).is_empty());
        assert!(packages(&["build", "app.ty"]).is_empty());
        assert!(packages(&["app.ty"]).is_empty());
    }

    #[test]
    fn a_single_file_test_build_needs_testthat_only() {
        assert_eq!(packages(&["build", "--test", "app.ty"]), &["testthat"]);
    }

    #[test]
    fn package_commands_need_their_packages() {
        assert_eq!(packages(&["test"]), &crate::r_deps::REQUIRED_PACKAGES);
        assert_eq!(packages(&["document"]), &["devtools", "roxygen2"]);
        assert_eq!(packages(&["build", "--test"]), &["devtools", "roxygen2"]);
        assert_eq!(packages(&["load"]), &["devtools"]);
    }
}
