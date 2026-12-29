//! Project management utilities for TypR CLI
//!
//! Provides functions for:
//! - Creating new projects
//! - Building and checking projects
//! - Running tests
//! - Package management

use crate::cache;
use crate::engine::{parse_code, parse_code_from_str, parse_code_with_info, write_std_for_type_checking};
use crate::progress::Step;
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::fs::File;
use std::fs::OpenOptions;
use std::io::Write;
use std::path::Path;
use std::path::PathBuf;
use std::process::Command;
use typr_core::components::context::config::Environment;
use typr_core::components::context::config::Target;
use typr_core::components::context::Context;
use typr_core::components::error_message::help_data::HelpData;
use typr_core::components::error_message::help_message::ErrorMsg;
use typr_core::components::error_message::syntax_error::SyntaxError;
use typr_core::components::error_message::typr_error::TypRError;
use typr_core::components::language::r_name_string;
use typr_core::components::language::var::Var;
use typr_core::components::language::Lang;
use typr_core::components::r#type::type_system::TypeSystem;
use typr_core::processes::conformance::FileRole;
use typr_core::processes::rust_backend::Platform;
use typr_core::processes::schema::export_schema;
use typr_core::processes::schema::{Literal, Node, Range, Refine};
use typr_core::processes::spg::build_spg_from_items;
use typr_core::processes::spg::model::{NodePayload, Spg, Visibility};
use typr_core::processes::type_checking::type_checker::TypeChecker;

/// Options for the `typr debug` subcommand
#[derive(Debug, Clone, Default)]
pub struct DebugOptions {
    pub show_ast: bool,
    pub show_types: bool,
    pub show_r: bool,
    pub write_json: bool,
    pub show_files: bool,
}

/// Render a pipeline step heading with consistent formatting
fn print_step(title: &str) {
    println!("\n{}", "─".repeat(60));
    println!("  ▶ {}", title);
    println!("{}", "─".repeat(60));
}

/// Prints every syntax error collected while parsing (entry file + every
/// imported module), and reports whether any of them represents code
/// silently dropped from the AST (`SyntaxError::UnknownElement`) or a
/// forbidden-outright construct (`SyntaxError::SingleLetterTypeName`,
/// `SyntaxError::KeywordRecordPositionalElements`) — the only kinds serious
/// enough to abort the pipeline. Everything else (forgotten semicolons, `//`
/// comments, `let`/`type` mixups, ...) is fully recovered by the parser
/// already and is only printed as a heads-up.
///
/// Previously these were parsed and thrown away entirely by
/// `engine::parse_code`/`parse_code_with_info`/`parse_code_from_str` — a
/// stray `//` comment or any other unparseable trailing statement could
/// silently vanish from a build with zero indication anything was wrong.
///
/// `SingleLetterTypeName` is fatal rather than a warning even though the
/// parser now recovers a full `Lang::Alias` for it: a single-letter alias
/// name (`type A <- ...;`) was never usable before this recovery existed (it
/// silently collapsed to nothing), and it collides with the single-uppercase-
/// letter convention reserved for generics — so there is no working project
/// that failing here could break, and letting it through as a mere warning
/// risks confusing generic-collision bugs downstream.
///
/// `KeywordRecordPositionalElements` (P3 of the syntax-safety plan) is fatal
/// for the same reason, not legalized: `list{1, 2, 3}` used to silently
/// become a positional tuple (indistinguishable from a typo of `list{ x = 1,
/// y = 2 }`) while `record{1, 2, 3}`/`object{1, 2, 3}` misparsed even more
/// confusingly (bare identifier + dangling `{...}`). A repo-wide grep found
/// no existing project relying on the brace-positional form — `list(...)`
/// (parens) remains the working, unaffected way to build positional tuples.
///
/// `TupleDestructureArityMismatch` (T1 of the type-checking edge-case audit)
/// is fatal too: under-binding (`let :{a, b} <- :{1, 2, 3};`) used to drop
/// the extra element with zero diagnostic anywhere, and over-binding fell
/// through to a generic, badly-localized `Unknown element` error pointing at
/// `std.ty` instead of the user's file — neither is a state any working
/// project depends on, and treating it as a mere warning would leave the
/// silent-data-loss case exactly as silent as before.
/// `HiddenNameAfterDot` (`x..f()`) and `PublicHiddenName` (`@pub let .x`)
/// are fatal from day one: both only became reachable when hidden `.names`
/// were introduced (`x..f` didn't parse at all before), so no existing
/// project can depend on them, and each is a contradiction rather than a
/// style slip — the recovered AST would silently pick one reading.
/// `StructuralBoundSuffix` (`tuple{int}@A`) and `ExactOnNonRecord` (`exact int`) are fatal for the same reason:
/// the suffix used to be dropped without a word, so the code never meant what
/// it said, and no project in the corpus spells it.
fn report_syntax_errors(errors: Vec<SyntaxError>) -> bool {
    if errors.is_empty() {
        return false;
    }
    let (fatal, warnings): (Vec<_>, Vec<_>) = errors.into_iter().partition(|e| {
        matches!(
            e,
            SyntaxError::UnknownElement { .. }
                | SyntaxError::SingleLetterTypeName { .. }
                | SyntaxError::KeywordRecordPositionalElements { .. }
                | SyntaxError::TupleDestructureArityMismatch { .. }
                | SyntaxError::HiddenNameAfterDot(..)
                | SyntaxError::PublicHiddenName { .. }
                | SyntaxError::UnknownTarget { .. }
                | SyntaxError::ExternRName { .. }
                | SyntaxError::StructuralBoundSuffix(..)
                | SyntaxError::ExactOnNonRecord(..)
                | SyntaxError::AdjacentTypes(..)
                | SyntaxError::NamedArgumentColon { .. }
                | SyntaxError::ReservedOperator { .. }
        )
    });
    if !warnings.is_empty() {
        eprintln!("Syntax warnings:");
        for err in warnings {
            eprintln!("  - {}", err.display());
        }
    }
    if !fatal.is_empty() {
        eprintln!("Syntax errors found (some source code could not be parsed and was dropped):");
        for err in &fatal {
            eprintln!("  - {}", err.clone().display());
        }
    }
    !fatal.is_empty()
}

/// Prints on stderr the warnings about the `#! gen` annotations. They never
/// fail a command (decision 0041).
fn warn_annotations(context: &Context, program: &Lang) {
    for warning in typr_core::processes::schema::gen_annotations::check_annotations(context, program) {
        eprintln!("{}", warning.display());
    }
}

/// Name of the file of `edge_<Type>` functions (`typr build --edge`).
const EDGE_FILE: &str = "typr_edge.R";

fn is_generated_edge_file(path: &Path) -> bool {
    use typr_core::processes::schema::edge_cases::HEADER;
    fs::read_to_string(path).is_ok_and(|content| content.starts_with(HEADER))
}

/// Writes the `edge_<Type>` functions in `r_dir` when asked to, and keeps an
/// earlier file up to date otherwise: `typr test` rebuilds without `--edge`,
/// and stale cases would contradict the new validators. A file TypR did not
/// generate is left alone.
fn write_edge_cases(context: &Context, program: &Lang, r_dir: &Path, requested: bool) {
    let path = r_dir.join(EDGE_FILE);
    let ours = is_generated_edge_file(&path);
    if requested && path.exists() && !ours {
        eprintln!(
            "error: `{}` was not generated by TypR: not overwriting it",
            path.display()
        );
        std::process::exit(1);
    }
    if !requested && !ours {
        return;
    }
    let edge = typr_core::processes::schema::edge_cases::edge_cases(context, program);
    for warning in &edge.warnings {
        eprintln!("warning: {warning}");
    }
    let written = match &edge.code {
        Some(code) => fs::write(&path, code),
        None => {
            eprintln!("warning: no record or data frame type: no edge cases");
            if ours {
                fs::remove_file(&path)
            } else {
                Ok(())
            }
        }
    };
    if let Err(e) = written {
        eprintln!("error: cannot write `{}`: {e}", path.display());
        std::process::exit(1);
    }
}

/// Pretty-print a Lang AST tree, omitting noise like HelpData
fn print_ast(lang: &Lang, indent: usize) -> String {
    use Lang::*;
    let pad = "  ".repeat(indent);
    let result = match lang {
        Number { value, .. } => format!("{}Number({})", pad, value),
        Integer { value, .. } => format!("{}Integer({})", pad, value),
        Bool { value, .. } => format!("{}Bool({})", pad, value),
        Char { value, .. } => format!("{}Char({:?})", pad, value),
        Variable { name, is_opaque, .. } => {
            let op = if *is_opaque { " (opaque)" } else { "" };
            format!("{}Variable({}{})", pad, name, op)
        }
        Let {
            variable,
            r#type,
            expression,
            is_public,
            ..
        } => {
            let pub_ = if *is_public { "@pub " } else { "" };
            let var = Var::from_language((**variable).clone())
                .map(|v| v.get_name())
                .unwrap_or_default();
            let ty = r#type.pretty();
            let ty_str = if ty == "Empty" {
                String::new()
            } else {
                format!(" : {}", ty)
            };
            format!(
                "{}{}let {}{}\n{}",
                pad,
                pub_,
                var,
                ty_str,
                print_ast(expression, indent + 1)
            )
        }
        Function {
            parameters,
            return_type,
            body,
            ..
        } => {
            let params: Vec<String> = parameters
                .iter()
                .map(|p| format!("{}: {}", p.get_argument_str(), p.get_type().pretty()))
                .collect();
            let ret = return_type.pretty();
            format!(
                "{}fn({}) -> {}\n{}",
                pad,
                params.join(", "),
                ret,
                print_ast(body, indent + 1)
            )
        }
        Lambda { parameters, body, .. } => {
            let params: Vec<String> = parameters.iter().map(|p| p.simple_print()).collect();
            format!(
                "{}fn({}) {{ ... }}\n{}",
                pad,
                params.join(", "),
                print_ast(body, indent + 1)
            )
        }
        FunctionApp {
            identifier, arguments, ..
        } => {
            let name = match identifier.as_ref() {
                Variable { name, .. } => name.clone(),
                other => other.simple_print(),
            };
            let args: Vec<String> = arguments.iter().map(|a| print_ast(a, 0)).collect();
            format!("{}{}({})", pad, name, args.join(", "))
        }
        Alias {
            identifier,
            parameters,
            target_type,
            is_public,
            ..
        } => {
            let pub_ = if *is_public { "@pub " } else { "" };
            let name = Var::from_language((**identifier).clone())
                .map(|v| v.get_name())
                .unwrap_or_default();
            let params: Vec<String> = parameters.iter().map(|p| p.pretty()).collect();
            let params_str = if params.is_empty() {
                String::new()
            } else {
                format!("<{}>", params.join(", "))
            };
            format!("{}{}type {}{} <- {}", pad, pub_, name, params_str, target_type.pretty())
        }
        Lines { value, .. } => {
            let items: Vec<String> = value.iter().map(|l| print_ast(l, indent + 1)).collect();
            format!("{}Sequence\n{}", pad, items.join("\n"))
        }
        Scope { body, .. } => {
            let items: Vec<String> = body.iter().map(|l| print_ast(l, indent + 1)).collect();
            format!("{}Scope\n{}", pad, items.join("\n"))
        }
        Operator { operator, rhs, lhs, .. } => {
            let op_str = format!("{}", operator);
            let rhs_str = print_ast(rhs, indent + 1);
            let lhs_str = print_ast(lhs, indent + 1);
            format!("{}({})\n{}\n{}", pad, op_str, rhs_str, lhs_str)
        }
        If {
            condition,
            if_block,
            else_block,
            ..
        } => {
            format!(
                "{}if\n{}\n{}then:\n{}\n{}else:\n{}",
                pad,
                print_ast(condition, indent + 1),
                pad,
                print_ast(if_block, indent + 1),
                pad,
                print_ast(else_block, indent + 1)
            )
        }
        Match { target, branches, .. } => {
            let branches_str: Vec<String> = branches
                .iter()
                .map(|(pat, body)| format!("{}  {} =>\n{}", pad, print_ast(pat, 0), print_ast(body, indent + 2)))
                .collect();
            format!(
                "{}match\n{}\n{}cases:\n{}",
                pad,
                print_ast(target, indent + 1),
                pad,
                branches_str.join("\n")
            )
        }
        Module { name, body, .. } => {
            let items: Vec<String> = body.iter().map(|l| print_ast(l, indent + 1)).collect();
            format!("{}module {}\n{}", pad, name, items.join("\n"))
        }
        ConstructorCall { type_name, fields, .. } => {
            let args: Vec<String> = fields
                .iter()
                .map(|a| format!("{} = {}", a.0, print_ast(&a.1, 0)))
                .collect();
            format!("{}{}:{{ {} }}", pad, type_name, args.join(", "))
        }
        Tag { name, value, .. } => {
            format!("{}.{}({})", pad, name, print_ast(value, 0))
        }
        List { value, .. } => {
            let fields: Vec<String> = value
                .iter()
                .map(|a| format!("{} = {}", a.0, print_ast(&a.1, 0)))
                .collect();
            format!("{}:{{ {} }}", pad, fields.join(", "))
        }
        Null(_) => format!("{}Null", pad),
        Empty(_) => format!("{}Empty", pad),
        Comment { value, .. } => format!("{}// {}", pad, value),
        Use { .. } => format!("{}use", pad),
        _ => format!("{}{}", pad, lang.simple_print()),
    };
    result
}

/// Add a new Debug subcommand to inspect the pipeline step by step
pub fn debug_file(path: &Path, opts: DebugOptions) {
    let show_all = !opts.show_ast && !opts.show_types && !opts.show_r && !opts.show_files;
    let source = match std::fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("Error reading file {:?}: {}", path, e);
            std::process::exit(1);
        }
    };

    println!("{}", "=".repeat(60));
    println!("  TypR Debug: {:?}", path);
    println!("{}", "=".repeat(60));

    // Step 1: Parse
    if show_all || opts.show_ast {
        print_step("Parsing");
        let result = typr_core::processes::parsing::parse_from_string_with_errors(&source, &path.to_string_lossy());
        println!("  AST ({:?} nodes):", path);
        println!("{}", print_ast(&result.ast, 1));

        if result.has_errors() {
            println!("\n  Syntax errors:");
            for err in &result.errors {
                println!("    - {}", err.simple_message());
            }
        }
    }

    // Step 2: Type-check
    if show_all || opts.show_types || opts.show_r || opts.show_files {
        print_step("Type Checking + Transpilation");
        let context = Context::default();
        let ast = typr_core::processes::parsing::parse_from_string(&source, &path.to_string_lossy());
        let type_checker = TypeChecker::new(context).typing_no_panic(&ast);

        if type_checker.has_errors() {
            println!("  Errors:");
            type_checker.show_errors();
        } else {
            let types = type_checker.get_types();
            for (i, ty) in types.iter().enumerate() {
                println!("  expr {} type: {}", i + 1, ty.pretty());
            }
            println!();
        }

        let final_context = type_checker.get_context();

        // Step 3: Transpile — show the full file as it would be executed by Rscript
        if show_all || opts.show_r {
            print_step("Full R File (as executed)");
            let transpiled = type_checker.clone().transpile();
            let preamble = "source('std.R', echo = FALSE)\nsource('generic_functions.R')\nsource('types.R')";
            println!("{}\n{}", preamble, transpiled);
        }

        // Step 4: Show intermediate generated files
        if show_all || opts.show_files {
            let type_annotations = final_context.get_type_anotations();
            let generic_functions = final_context
                .get_all_generic_functions()
                .iter()
                .map(|(var, _)| var.get_name())
                .filter(|x| !x.contains("<-"))
                .map(|fn_name| {
                    format!(
                        "{} <- function(x, ...) UseMethod('{}', x)",
                        fn_name,
                        fn_name.replace('`', "")
                    )
                })
                .collect::<Vec<_>>()
                .join("\n");

            print_step("generic_functions.R");
            println!("{}", generic_functions);

            print_step("types.R");
            println!("{}", type_annotations);
        }

        if opts.write_json {
            write_context_json(&final_context, &PathBuf::from("."));
            println!("  → context.json written");
        }
    }
}

/// Every R package the project names, in the order they become relevant:
/// `@extern pkg::fn` and `@importFrom pkg fn` declarations, then the
/// `Imports`/`Depends` fields of DESCRIPTION. These are the packages the
/// R-name cache is asked to cover.
fn project_r_packages(context: &Context, root: &Path) -> Vec<String> {
    let mut pkgs: Vec<String> = Vec::new();
    let mut push = |candidate: &str| {
        let name = candidate.trim();
        // Drop a version constraint (`dplyr (>= 1.0)`) and the `R` pseudo-dep.
        let name = name.split('(').next().unwrap_or(name).trim();
        if name.is_empty() || name == "R" || pkgs.iter().any(|p| p == name) {
            return;
        }
        pkgs.push(name.to_string());
    };

    let qualified = context
        .extern_fns
        .iter()
        .filter_map(|(_, r_name)| r_name.clone())
        .chain(context.import_from_fns.iter().map(|(_, target)| target.clone()));
    for target in qualified {
        if let Some((pkg, _)) = target.split_once("::") {
            push(pkg);
        }
    }

    if let Ok(description) = fs::read_to_string(root.join("DESCRIPTION")) {
        // DESCRIPTION fields continue onto following lines while indented, so
        // a field is read until the next line that starts in column zero.
        let mut in_dep_field = false;
        for line in description.lines() {
            let starts_field = line.chars().next().map(|c| !c.is_whitespace()).unwrap_or(false);
            if starts_field {
                in_dep_field = matches!(
                    line.split_once(':').map(|(f, _)| f.trim()),
                    Some("Imports") | Some("Depends")
                );
            }
            if !in_dep_field {
                continue;
            }
            let payload = line.split_once(':').map(|(_, v)| v).unwrap_or(line);
            for candidate in payload.split(',') {
                push(candidate);
            }
        }
    }
    pkgs
}

/// Phase C of soundness_transpilation.md: the base-R/S4 name-collision pass,
/// run right before `R/*.R` is written. `generated_r` is the transpiled
/// program body (used to detect a user-supplied `<name>.default` fallback
/// alongside typr's own `std.R`), `root` the directory holding `.typr_cache`.
///
/// Returns `(had_error, auto_defaults_r)`: whether an error-level finding was
/// reported (callers abort the build in that case), and the `<name>.default`
/// definitions `write_header` must emit next to the `UseMethod` stubs so a
/// shadowed plain R function stays reachable.
fn plan_r_names(context: &Context, generated_r: &str, root: &Path, strict_mode: bool) -> (bool, String) {
    // Overloads make `get_all_generic_functions` yield the same name several
    // times (one stub line per overload). Planning is per name, so collapse
    // them or a collision would be reported — and its `.default` generated —
    // once per overload.
    let stub_names = context
        .get_all_generic_functions()
        .iter()
        .map(|(var, _)| var.get_name().replace('`', ""))
        .filter(|x| !x.contains("<-"))
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect::<Vec<_>>();
    let ctor_names = context
        .record_aliases
        .iter()
        .map(|(name, _)| name.clone())
        .collect::<Vec<_>>();
    let signature_only = context
        .signature_fns
        .iter()
        .map(|n| n.replace('`', ""))
        .collect::<BTreeSet<_>>();
    // Names TypR's own bundled stdlib declares. A package the user imports may
    // export a homonym (Shiny's `div` vs TypR's arithmetic `div`); those must
    // never be forwarded to it — see `plan_generic_stubs`.
    let stdlib_owned = crate::standard_library::stdlib_declared_names();

    // The cache only has to cover packages this project actually names; the
    // embedded seed already covers base/stats/utils/methods, so a project with
    // no external dependency spawns no R subprocess here.
    let mut cache = crate::r_name_cache::RNameCache::load(root);
    let notes = cache.ensure_packages(&project_r_packages(context, root));
    let _ = cache.save(root);

    let plan = crate::r_name_lint::plan_generic_stubs(
        &stub_names,
        &signature_only,
        &stdlib_owned,
        generated_r,
        &cache,
        strict_mode,
    );
    let mut findings = plan.findings.clone();
    findings.extend(crate::r_name_lint::lint_record_constructor_names(&ctor_names, &cache));
    for note in notes {
        findings.push(crate::r_name_lint::LintFinding {
            severity: crate::r_name_lint::LintSeverity::Warning,
            name: String::new(),
            message: note,
        });
    }
    (
        crate::r_name_lint::report_findings(&findings),
        plan.render_auto_defaults(true),
    )
}

/// `auto_defaults` is the R source planned by [`plan_r_names`]: the
/// `<name>.default` fallbacks that keep a plain R function reachable after the
/// `UseMethod` stub below shadows it. Empty when nothing needs one.
pub fn write_header(context: Context, output_dir: &Path, environment: Environment, auto_defaults: &str) {
    let type_anotations = context.get_type_anotations();
    let c_types_include = if environment.is_project() {
        "#' @include generic_functions.R\n"
    } else {
        ""
    };
    let types_content = format!("{}{}", c_types_include, type_anotations);
    match environment {
        Environment::Repl => append_repl_chunk(&output_dir.join(".repl.R"), &types_content),
        _ => {
            let path = output_dir
                .join(context.get_environment().to_base_path())
                .join("types.R");
            cache::write_if_changed(&path, &types_content).unwrap();
        }
    }

    let include_tag = if environment.is_project() {
        "#' @include std.R\n"
    } else {
        ""
    };
    let generic_functions = context
        .get_all_generic_functions()
        .iter()
        .map(|(var, _)| var.get_name())
        .filter(|x| !x.contains("<-"))
        .filter(|x| !crate::r_name_lint::is_internal_generic_primitive(x))
        // One stub per name, however many signatures the function has.
        .filter({
            let mut seen = std::collections::HashSet::new();
            move |x| seen.insert(x.clone())
        })
        .map(|fn_name| {
            // A hidden `.name` stays out of the package's NAMESPACE.
            let export = if environment.is_project() && !fn_name.starts_with('.') {
                "#' @export\n"
            } else {
                ""
            }
            .to_string();
            format!(
                "{}{} <- function(x, ...) UseMethod('{}', x)",
                export,
                fn_name,
                fn_name.replace("`", "")
            )
        })
        .collect::<Vec<_>>()
        .join("\n");

    let generic_content = format!("{}{}\n{}", include_tag, generic_functions, auto_defaults);
    match environment {
        Environment::Repl => append_repl_chunk(&output_dir.join(".repl.R"), &generic_content),
        _ => {
            let path = output_dir
                .join(context.get_environment().to_string())
                .join("generic_functions.R");
            cache::write_if_changed(&path, &generic_content).unwrap();
        }
    }
}

/// Append one generated chunk to the REPL's single `.repl.R` file. The REPL
/// writes the types, the generic stubs and the user's code one after the other
/// into that file, so a chunk that does not end with a newline would run into
/// the next one: `.typr_register_tags(c(...))add <- function(x, ...)` is not
/// valid R, and every REPL input then failed.
fn append_repl_chunk(path: &Path, chunk: &str) {
    let mut app = OpenOptions::new().append(true).create(true).open(path).unwrap();
    app.write_all(chunk.as_bytes()).unwrap();
    if !chunk.is_empty() && !chunk.ends_with('\n') {
        app.write_all(b"\n").unwrap();
    }
}

/// Write the TypR project loader (load_module.R) to the project root.
/// Called by build_project so `typr run` can use it without devtools.
pub fn write_loader(project_root: &Path) {
    let loader = include_str!("../configs/src/load_module.R");
    let dest = project_root.join("load_module.R");
    cache::write_if_changed(&dest, loader).expect("Cannot write load_module.R");
}

pub fn write_to_r_lang(content: String, output_dir: &Path, file_name: &str, environment: Environment) {
    let rstd = include_str!("../configs/src/std.R");
    let std_path = output_dir.join("std.R");
    cache::write_if_changed(&std_path, rstd).unwrap();

    let app_path = output_dir.join(file_name);
    let preamble = match environment {
        Environment::Project => {
            // Top-level `mod foo;` deps collected during transpilation surface here
            // as `@include` tags in main.R's header so roxygen2 can order Collate.
            let main_includes = typr_core::processes::transpiling::take_main_includes()
                .iter()
                .map(|f| format!("#' @include {}\n", f))
                .collect::<String>();
            let main_imports = typr_core::processes::transpiling::take_main_import_froms()
                .iter()
                .map(|e| format!("#' @importFrom {}\n", e))
                .collect::<String>();
            format!(
                "#' @include std.R\n#' @include generic_functions.R\n#' @include types.R\n{}{}",
                main_includes, main_imports
            )
        }
        Environment::Repl | Environment::Wasm => String::new(),
        Environment::StandAlone => {
            "source('std.R', echo = FALSE)\nsource('generic_functions.R')\nsource('types.R')\n".to_string()
        }
    };
    let full_content = format!("{}{}", preamble, content);
    match environment {
        Environment::Repl => append_repl_chunk(&app_path, &full_content),
        _ => {
            // Project builds are a repeated dev-loop command (`typr build`),
            // so cache the formatted output by content hash — most files are
            // unchanged between builds and shouldn't pay for another `air`
            // spawn. One-off StandAlone runs skip the cache: no project root
            // to anchor `.typr_cache/` to, and no build loop to amortize it
            // over.
            let full_content = if environment.is_project() {
                let cache_dir = Path::new(cache::CACHE_DIR);
                crate::format_r::format_r_code_cached(&full_content, cache_dir)
            } else {
                crate::format_r::format_r_code(&full_content)
            };
            cache::write_if_changed(&app_path, &full_content).unwrap();
        }
    }
}

pub fn new(name: &str, uvr: bool) {
    println!("Creating the R package '{}'...", name);

    let current_dir = match std::env::current_dir() {
        Ok(dir) => dir,
        Err(e) => {
            eprintln!("Error obtaining current directory: {}", e);
            std::process::exit(1);
        }
    };

    let project_path = current_dir.join(name);

    if let Err(e) = fs::create_dir(&project_path) {
        eprintln!("Error creating project directory: {}", e);
        std::process::exit(1);
    }

    // Classic architecture of a R package
    let package_folders = vec![
        "R",         // R code
        "TypR",      // TypR code
        "man",       // Documentation
        "tests",     // Tests
        "data",      // Data
        "inst",      // Installed files
        "src",       // Source code (C++, Fortran, etc.)
        "vignettes", // Vignettes/tutorials
    ];

    for folder in package_folders {
        let folder_path = project_path.join(folder);
        if let Err(e) = fs::create_dir(&folder_path) {
            eprintln!("Warning: Unable to create the folder {}: {}", folder_path.display(), e);
        }
    }

    let tests_testthat = project_path.join("tests/testthat");
    if let Err(e) = fs::create_dir(&tests_testthat) {
        eprintln!("Warning: Unable to create the tests/testthat folder: {}", e);
    }

    let package_files = vec![
        (
            "DESCRIPTION",
            include_str!("../configs/DESCRIPTION").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            "NAMESPACE",
            include_str!("../configs/NAMESPACE").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            ".Rbuildignore",
            include_str!("../configs/.Rbuildignore").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            ".gitignore",
            include_str!("../configs/.gitignore").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            "TypR/main.ty",
            include_str!("../configs/main.ty").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            "R/.gitkeep",
            include_str!("../configs/.gitkeep").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            "tests/testthat.R",
            include_str!("../configs/testthat.R").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            "man/.gitkeep",
            include_str!("../configs/.gitkeep2").replace("{{PACKAGE_NAME}}", name),
        ),
        (
            "README.md",
            include_str!("../configs/README.md").replace("{{PACKAGE_NAME}}", name),
        ),
        ("rproj.Rproj", include_str!("../configs/rproj.Rproj").to_string()),
    ];

    for (file_path, content) in package_files {
        let full_path = project_path.join(file_path);
        if let Some(parent) = full_path.parent() {
            if let Err(e) = fs::create_dir_all(parent) {
                eprintln!("Warning: Unable to create parent directory {}: {}", parent.display(), e);
                continue;
            }
        }
        println!("Writing {} in '{:?}'", content.len(), full_path);
        if let Err(e) = fs::write(&full_path, content) {
            eprintln!(
                "Warning: Unable to create parent directory {}: {}",
                full_path.display(),
                e
            );
        }
    }

    println!("Package R '{}' successfully created!", name);

    if uvr {
        uvr_init(name, &project_path);
    }

    let package_structure = include_str!("../configs/package_structure.md").replace("{{PACKAGE_NAME}}", name);
    println!("{}", package_structure);

    let instructions = include_str!("../configs/instructions.md").replace("{{PACKAGE_NAME}}", name);
    println!("{}", instructions);
}

/// The targets a project builds for: `[project] targets` in `typr.toml`
/// (rfcs/0032-compilation-targets.md §7), `["r"]` when absent so an existing
/// project is unchanged. An unknown name stops the command.
pub fn project_targets(root: &Path) -> Vec<Target> {
    let declared = fs::read_to_string(root.join(crate::type_registry::PROJECT_CONFIG_NAME))
        .ok()
        .and_then(|src| src.parse::<toml::Value>().ok())
        .and_then(|v| v.get("project")?.get("targets")?.as_array().cloned());
    let Some(names) = declared else { return vec![Target::R] };
    let mut targets = Vec::new();
    for name in names.iter().filter_map(|n| n.as_str()) {
        match name.parse::<Target>() {
            Ok(t) if !targets.contains(&t) => targets.push(t),
            Ok(_) => {}
            Err(bad) => {
                eprintln!(
                    "error: unknown target `{bad}` in typr.toml [project] targets (valid: {})",
                    Target::NAMES.join(", ")
                );
                std::process::exit(1);
            }
        }
    }
    if targets.is_empty() {
        vec![Target::R]
    } else {
        targets
    }
}

/// `--target t` narrows the check to one target; it must be one the project declares.
fn targets_to_check(root: &Path, requested: Option<&str>) -> Vec<Target> {
    let declared = project_targets(root);
    let Some(name) = requested else { return declared };
    match name.parse::<Target>() {
        // A one-off `--target rust` on an `r`-only project is how you ask
        // "how far is this project from portable?" (RFC §Step 1), so it needn't be declared.
        Ok(t) => vec![t],
        Err(bad) => {
            eprintln!("error: unknown target `{bad}` (valid: {})", Target::NAMES.join(", "));
            std::process::exit(1);
        }
    }
}

/// The availability pass (RFC §4): every root must be available on every
/// checked target. Returns whether it found an error.
fn check_availability(lang: &Lang, context: &Context, targets: &[Target]) -> bool {
    let stdlib = typr_core::processes::availability::StdlibAvailability::from_context(context)
        .with_targets(crate::standard_library::declared_targets());
    let errors = typr_core::processes::availability::check(lang, &stdlib, targets);
    if errors.is_empty() {
        return false;
    }
    let step = Step::new("Checking targets");
    step.fail();
    eprintln!("Target availability errors found:");
    for error in errors {
        eprintln!("{}", error.display());
    }
    true
}

/// Stop before doing any work when the project pins `r_version` in `uvr.toml`
/// and the R on this machine is missing or does not satisfy it.
fn enforce_r_constraint() {
    if let Err(msg) = crate::toolchain::require_project_r(Path::new(".")) {
        eprintln!("error: {msg}");
        std::process::exit(1);
    }
}

pub fn check_project(target: Option<&str>) {
    enforce_r_constraint();
    let targets = targets_to_check(Path::new("."), target);
    let context = crate::standard_library::load_project_type_definitions(
        Path::new("."),
        Context::default().set_environment(Environment::Project),
    );

    let step = Step::new("Parsing");
    let (program, mut syntax_errors) = parse_code(&PathBuf::from("TypR/main.ty"), context.get_environment());
    let contracts = crate::contracts::load(Path::new("."), context.get_environment());
    syntax_errors.extend(contracts.syntax_errors.clone());
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();
    let lang = crate::contracts::weave(&contracts, program.clone());

    let step = Step::new("Type checking");
    let type_checker = TypeChecker::new(context.clone()).typing_no_panic(&lang);
    let contract_errors = crate::contracts::errors(&contracts, &program, &type_checker.get_context());
    if type_checker.has_errors() || !contract_errors.is_empty() {
        step.fail();
        eprintln!("Type errors found:");
        type_checker.show_errors();
        crate::contracts::show(&contract_errors);
        std::process::exit(1);
    }
    step.done();
    warn_annotations(&type_checker.get_context(), &lang);
    if check_availability(&lang, &context, &targets) {
        std::process::exit(1);
    }
    crate::r_manifest::warn(Path::new("."));
    println!("Code verification successful!");
}

pub fn check_file(path: &PathBuf, target: Option<&str>) {
    // The file may be given from anywhere inside the project (e.g. from
    // `TypR/`), so anchor everything on the project root, not the cwd.
    let dir = crate::metaprogramming::find_project_root(&path.to_string_lossy()).unwrap_or_else(|| PathBuf::from("."));
    let targets = targets_to_check(&dir, target);
    let context = crate::standard_library::load_project_type_definitions(
        &dir,
        Context::default().set_environment(Environment::Project),
    );
    write_std_for_type_checking(&dir);
    let role = crate::contracts::role_in(&dir, path);
    if role == FileRole::Contract {
        return check_contract_file(&dir, path, context);
    }

    let step = Step::new("Parsing");
    let (program, mut syntax_errors) = parse_code(path, context.get_environment());
    // A file of `TypR/` sees the types of `spec/`, as it does in a project check
    // (rfcs/0037-project-ledger.md): checking it alone must not report them as unknown.
    let contracts = match role {
        FileRole::Program => crate::contracts::load(&dir, context.get_environment()),
        _ => crate::contracts::Loaded::default(),
    };
    syntax_errors.extend(contracts.syntax_errors.clone());
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();
    // The entry point is the whole program: the contract's tests and promises apply to it.
    // Any other file of `TypR/` gets the contract's types only.
    let is_entry = std::path::absolute(path).ok() == std::path::absolute(dir.join("TypR/main.ty")).ok();
    let contract = if is_entry {
        contracts.contract.clone()
    } else {
        contracts.contract.types_only()
    };
    let lang = typr_core::processes::conformance::weave(&contract, program.clone());

    let step = Step::new("Type checking");
    let type_checker = TypeChecker::new(context.clone()).typing_no_panic(&lang);
    write_context_json(&type_checker.get_context(), &dir);
    let mut contract_errors = typr_core::processes::conformance::redeclared(&contract, &program);
    if is_entry {
        contract_errors.extend(crate::contracts::errors(
            &contracts,
            &program,
            &type_checker.get_context(),
        ));
    }
    if type_checker.has_errors() || !contract_errors.is_empty() {
        step.fail();
        eprintln!("Type errors found:");
        type_checker.show_errors();
        crate::contracts::show(&contract_errors);
        std::process::exit(1);
    }
    step.done();
    warn_annotations(&type_checker.get_context(), &lang);
    if check_availability(&lang, &context, &targets) {
        std::process::exit(1);
    }
    crate::r_manifest::warn(&dir);
    println!("File verification {:?} successful!", path);
}

/// `typr check spec/<file>.spec.ty`: the contract file is checked first on its own (the types
/// of the other contract files, then the file, its signatures standing for the promised
/// functions), which is the verdict; then, when the project has a `TypR/main.ty`, how far
/// `TypR/` conforms to it, reported without failing: before the code exists every promise is
/// missing, and the project check (`typr check`) is the gate for conformance.
fn check_contract_file(dir: &Path, path: &PathBuf, context: Context) {
    use typr_core::processes::conformance;
    let environment = context.get_environment();

    let step = Step::new("Parsing");
    // Not expanded: a `mod` in a contract file is `T067`, not a module of `TypR/` to read.
    let (own, syntax_errors) = crate::engine::parse_code_unexpanded(path);
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();
    // Another contract file that does not parse is left out, not a reason to fail this one.
    let others = crate::contracts::load_except(dir, environment, Some(path));
    for broken in &others.unparsable {
        eprintln!("warning: {broken} does not parse; checking without it (run `typr check {broken}`).");
    }
    let (own_contract, body_errors) = conformance::split(&own);

    let step = Step::new("Type checking");
    let alone = conformance::standalone(&others.contract, own.clone());
    let type_checker = TypeChecker::new(context.clone()).typing_no_panic(&alone);
    write_context_json(&type_checker.get_context(), dir);
    if type_checker.has_errors() || !body_errors.is_empty() {
        step.fail();
        eprintln!("Type errors found:");
        type_checker.show_errors();
        crate::contracts::show(&body_errors);
        std::process::exit(1);
    }
    step.done();

    let main = dir.join("TypR/main.ty");
    if main.is_file() {
        let step = Step::new("Conformance of TypR/");
        let (program, syntax_errors) = parse_code(&main, environment);
        if !syntax_errors.is_empty() {
            step.fail();
            eprintln!("TypR/ does not parse: run `typr check` for the details.");
        } else {
            let mut contract = others.contract.clone();
            contract.extend(own_contract);
            let checked = TypeChecker::new(context.clone())
                .typing_no_panic(&conformance::weave_pending(&contract, program.clone()));
            let own_file = std::path::absolute(path).unwrap_or_else(|_| path.clone());
            let in_this_file = |error: &TypRError| {
                error
                    .get_help_data()
                    .is_some_and(|h| std::path::absolute(h.get_file_name()).ok().as_ref() == Some(&own_file))
            };
            let mut findings: Vec<TypRError> = checked
                .get_errors()
                .iter()
                .filter(|e| in_this_file(e))
                .cloned()
                .collect();
            findings.extend(conformance::redeclared(&contract, &program));
            findings.extend(
                conformance::verify(&contract, &program, &checked.get_context())
                    .into_iter()
                    .filter(|e| in_this_file(e)),
            );
            if findings.is_empty() {
                step.done();
            } else {
                step.fail();
                eprintln!("TypR/ does not conform to this contract yet:");
                crate::contracts::show(&findings);
                println!(
                    "Contract {:?} is valid; TypR/ does not conform to it yet ({} finding(s) above).",
                    path,
                    findings.len()
                );
                return;
            }
        }
    }
    println!("Contract verification {:?} successful!", path);
}

/// The target `typr build|run` works for: `--target`, else the first target the project
/// declares (`r` for a bare file or an old project).
pub fn build_target(file: Option<&Path>, requested: Option<&str>) -> Target {
    if let Some(name) = requested {
        return name.parse::<Target>().unwrap_or_else(|bad| {
            eprintln!("error: unknown target `{bad}` (valid: {})", Target::NAMES.join(", "));
            std::process::exit(1);
        });
    }
    let root = match file {
        Some(f) => crate::metaprogramming::find_project_root(&f.to_string_lossy()),
        None => Some(PathBuf::from(".")),
    };
    root.map(|r| project_targets(&r))
        .and_then(|t| t.first().copied())
        .unwrap_or(Target::R)
}

/// `typr build|run --target rust` (rfcs/0032-compilation-targets.md §7, Step 3): type-check,
/// check availability on `rust`, lower to the typed IR, write a Cargo project under
/// `target/rust/` and build it. `file` is a single source file; without it the project's
/// `TypR/main.ty` is used. Returns the path of the generated manifest.
pub fn rust_build(file: Option<&Path>, run: bool, platform: Option<&str>) {
    let entry = file
        .map(|p| p.to_path_buf())
        .unwrap_or_else(|| PathBuf::from("TypR/main.ty"));
    let root =
        crate::metaprogramming::find_project_root(&entry.to_string_lossy()).unwrap_or_else(|| PathBuf::from("."));
    let context = crate::standard_library::load_project_type_definitions(
        &root,
        Context::default().set_environment(Environment::Project),
    );
    write_std_for_type_checking(&root);

    let step = Step::new("Parsing");
    let (lang, syntax_errors) = parse_code(&entry, context.get_environment());
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();

    let step = Step::new("Type checking");
    let (program, errors) = typr_core::processes::ir::check_and_lower(&context, &lang);
    if !errors.is_empty() {
        step.fail();
        eprintln!("Type errors found:");
        for error in errors {
            eprintln!("{}", error.display());
        }
        std::process::exit(1);
    }
    step.done();
    if check_availability(&lang, &context, &[Target::Rust]) {
        std::process::exit(1);
    }

    let platform = rust_platform(&root, platform);
    if run && platform != Platform::Bin {
        eprintln!("error: `typr run` needs the `bin` platform; `{platform}` produces a library (use `typr build`)");
        std::process::exit(1);
    }
    if platform == Platform::Extendr {
        let errors = typr_core::processes::rust_backend::boundary_errors(&program);
        if !errors.is_empty() {
            let step = Step::new("Checking the R boundary");
            step.fail();
            eprintln!("Export errors found:");
            for error in errors {
                eprintln!("{}", error.display());
            }
            std::process::exit(1);
        }
    }

    let step = Step::new("Generating Rust");
    let crate_name = rust_crate_name(&root);
    let options = typr_core::processes::rust_backend::Options {
        platform,
        module_name: crate_name.clone(),
    };
    let generated = match typr_core::processes::rust_backend::emit_with(&program, &options) {
        Ok(out) => out,
        Err(errors) => {
            step.fail();
            eprintln!("Cannot compile to `rust`:");
            for e in errors {
                eprintln!("  - {e}");
            }
            std::process::exit(1);
        }
    };
    let out = root.join("target").join("rust");
    if let Err(e) = fs::create_dir_all(out.join("src")) {
        step.fail();
        eprintln!("error: cannot create {}: {e}", out.display());
        std::process::exit(1);
    }
    let (lib_section, dependencies) = match platform {
        Platform::Bin => ("", ""),
        Platform::Lib => ("\n[lib]\npath = \"src/lib.rs\"\n", ""),
        Platform::Wasm => ("\n[lib]\npath = \"src/lib.rs\"\ncrate-type = [\"cdylib\"]\n", ""),
        Platform::Extendr => (
            "\n[lib]\npath = \"src/lib.rs\"\ncrate-type = [\"staticlib\"]\n",
            "extendr-api = \"*\"\n",
        ),
    };
    let manifest = format!(
        "# Generated by `typr build --target rust`. A build artifact: do not edit.\n[package]\nname = \"{crate_name}\"\nversion = \"0.1.0\"\nedition = \"2021\"\n{lib_section}\n[workspace]\n\n[dependencies]\n{dependencies}"
    );
    let mut written = fs::write(out.join("Cargo.toml"), manifest).is_ok()
        && fs::write(out.join("src").join(platform.entry_file()), &generated.source).is_ok();
    if let Some(wrappers) = &generated.r_wrappers {
        written = written
            && fs::create_dir_all(out.join("R")).is_ok()
            && fs::write(out.join("R").join("extendr-wrappers.R"), wrappers).is_ok();
    }
    if !written {
        step.fail();
        eprintln!("error: cannot write the Cargo project under {}", out.display());
        std::process::exit(1);
    }
    step.done();

    let mut cargo = Command::new("cargo");
    cargo
        .arg(if run { "run" } else { "build" })
        .arg("--quiet")
        .arg("--manifest-path")
        .arg(out.join("Cargo.toml"));
    if platform == Platform::Wasm {
        cargo.args(["--target", "wasm32-unknown-unknown"]);
    }
    match cargo.status() {
        Ok(status) if status.success() => {
            if !run {
                println!("Rust project built in {}", out.display());
            }
        }
        Ok(status) => std::process::exit(status.code().unwrap_or(1)),
        Err(e) => {
            eprintln!("error: cannot run `cargo`: {e}");
            std::process::exit(1);
        }
    }
}

/// `--platform`, else `[rust] platform` in `typr.toml`, else `bin`.
fn rust_platform(root: &Path, requested: Option<&str>) -> Platform {
    let configured = fs::read_to_string(root.join(crate::type_registry::PROJECT_CONFIG_NAME))
        .ok()
        .and_then(|src| src.parse::<toml::Value>().ok())
        .and_then(|v| v.get("rust")?.get("platform")?.as_str().map(String::from));
    match requested.map(String::from).or(configured) {
        None => Platform::Bin,
        Some(name) => name.parse::<Platform>().unwrap_or_else(|bad| {
            eprintln!(
                "error: unknown platform `{bad}` (valid: {})",
                Platform::NAMES.join(", ")
            );
            std::process::exit(1);
        }),
    }
}

/// `[rust] crate_name` in `typr.toml`, else the project directory's name in snake case.
fn rust_crate_name(root: &Path) -> String {
    let configured = fs::read_to_string(root.join(crate::type_registry::PROJECT_CONFIG_NAME))
        .ok()
        .and_then(|src| src.parse::<toml::Value>().ok())
        .and_then(|v| v.get("rust")?.get("crate_name")?.as_str().map(String::from));
    let raw = configured.unwrap_or_else(|| {
        root.canonicalize()
            .ok()
            .and_then(|p| p.file_name().map(|n| n.to_string_lossy().to_string()))
            .unwrap_or_else(|| "typr_out".to_string())
    });
    let mut name: String = raw
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() {
                c.to_ascii_lowercase()
            } else {
                '_'
            }
        })
        .collect();
    if name.is_empty() || name.starts_with(|c: char| c.is_ascii_digit()) {
        name.insert_str(0, "typr_");
    }
    name
}

/// `typr ir FILE`: type-check a file and print its typed IR. Type errors are reported and stop
/// the command: an IR with `?` types is not worth reading.
pub fn ir_file(path: &Path) {
    let dir = crate::metaprogramming::find_project_root(&path.to_string_lossy()).unwrap_or_else(|| PathBuf::from("."));
    let context = crate::standard_library::load_project_type_definitions(
        &dir,
        Context::default().set_environment(Environment::Project),
    );
    write_std_for_type_checking(&dir);

    let (lang, syntax_errors) = parse_code(path, context.get_environment());
    if report_syntax_errors(syntax_errors) {
        std::process::exit(1);
    }
    let (program, errors) = typr_core::processes::ir::check_and_lower(&context, &lang);
    if !errors.is_empty() {
        eprintln!("Type errors found:");
        for error in errors {
            eprintln!("{}", error.display());
        }
        std::process::exit(1);
    }
    print!("{program}");
}

/// `typr schema [FILE]`: type-check a file (the project's `TypR/main.ty` without
/// one) and print its type declarations as JSON on stdout. Writes nothing else
/// there, and stops on type errors: a schema with unresolved types would lie.
pub fn schema_file(file: Option<&Path>) {
    let path = file
        .map(Path::to_path_buf)
        .unwrap_or_else(|| PathBuf::from("TypR/main.ty"));
    if !path.is_file() {
        eprintln!("error: file `{}` not found", path.display());
        std::process::exit(1);
    }
    let dir = crate::metaprogramming::find_project_root(&path.to_string_lossy()).unwrap_or_else(|| PathBuf::from("."));
    let context = crate::standard_library::load_project_type_definitions(
        &dir,
        Context::default().set_environment(Environment::Project),
    );

    let (lang, syntax_errors) = parse_code(&path, context.get_environment());
    if report_syntax_errors(syntax_errors) {
        std::process::exit(1);
    }
    let type_checker = TypeChecker::new(context).typing_no_panic(&lang);
    if type_checker.has_errors() {
        // Diagnostics may point into the standard library.
        write_std_for_type_checking(&dir);
        eprintln!("Type errors found:");
        type_checker.show_errors();
        std::process::exit(1);
    }
    warn_annotations(&type_checker.get_context(), &lang);
    let mut schema = typr_core::processes::schema::export_schema(&type_checker.get_context(), &lang);
    schema.generator.sources = single_file_source_hash(&dir, &path).unwrap_or_else(|error| {
        eprintln!("error: cannot hash schema source: {error}");
        std::process::exit(1);
    });
    let package = get_package_name().unwrap_or_else(|_| "unknown".to_string());
    for (_, declaration) in &mut schema.types.0 {
        declaration.package = declaration.exported.then(|| package.clone());
    }
    match serde_json::to_string_pretty(&schema) {
        Ok(json) => println!("{json}"),
        Err(e) => {
            eprintln!("error: cannot serialise the schema: {e}");
            std::process::exit(1);
        }
    }
}

/// Build a ROxygen2 comment block for a function node from the SPG.
///
/// Deliberately does *not* repeat the node's title/description here: a TypR
/// doc-comment is itself a real `Lang::Comment` AST node sitting right above
/// the declaration, so the transpiler already emits it verbatim as a plain
/// `# ...` R comment immediately before this block gets injected. Re-stating
/// the same text as `#' ...` roxygen prose would just duplicate it — this
/// block only adds information the plain comment doesn't carry (the
/// per-parameter/return types).
fn roxygen_function_block(params: &[(String, String)], returns: &str) -> String {
    let mut lines: Vec<String> = Vec::new();
    for (name, ty) in params {
        lines.push(format!("#' @param {} \\code{{{}}}", name, ty));
    }
    if !returns.is_empty() && returns != "Empty" {
        lines.push(format!("#' @return \\code{{{}}}", returns));
    }
    lines.join("\n")
}

/// Build a ROxygen2 comment block for a plain exported/public variable's
/// type — the `@format` analogue of a function's `@param`/`@return` block,
/// since a `name <- <value>` binding isn't function-shaped in the generated R.
/// Same rationale as `roxygen_function_block` for not repeating the doc-comment.
fn roxygen_variable_block(type_str: &str) -> String {
    format!("#' @format \\code{{{}}}", type_str)
}

/// P1 (`name <- function`) / P3 (`name <- Mod$name`) injection pair shared by
/// every node whose generated R is a `name <- function(...)` constructor
/// (typed functions, and record/scalar alias constructor/annotator/validator
/// pipelines — see the `Lang::Alias` transpilation arm). Unlike a typed
/// function, an alias constructor never gets an S3 `@method` stub, so there
/// is no P2 pattern here.
fn ctor_roxygen_entries(node: &typr_core::processes::spg::model::Node, block: &str) -> Option<Vec<(String, String)>> {
    if block.is_empty() {
        return None;
    }
    let name = &node.name;
    let mut entries = vec![(
        format!("#' @export\n{} <- function", name),
        format!("{}\n#' @export\n{} <- function", block, name),
    )];
    if !node.module_path.is_empty() {
        let mod_path = node.module_path.join("$");
        entries.push((
            format!("#' @export\n{} <- {}${}", name, mod_path, name),
            format!("{}\n#' @export\n{} <- {}${}", block, name, mod_path, name),
        ));
    }
    Some(entries)
}

/// Build (pattern, replacement) pairs for ROxygen2 injection from the SPG.
///
/// Per-payload injection patterns, all keyed off the literal `#' @export`
/// tag the transpiler already emits at that binding's declaration site:
/// - `Function`: P2 S3 method (`#' @export\n#' @method name Class`), P1 plain
///   fn (`#' @export\nname <- function`), P3 re-export
///   (`#' @export\nname <- Module$name`).
/// - `Record`/`Alias` (record and scalar type aliases): P1/P3 only, via
///   `ctor_roxygen_entries` — their generated constructor is also
///   `name <- function(...)`, so they reuse the same patterns with a
///   `@param`/`@return` block built from their fields/underlying type.
/// - `Variable` (a plain annotated `let`): its own P1'/P3' pair, since the
///   generated R is a bare assignment (`name <- value`), not a function.
///
/// P1/P2 match in main.R (top-level) and in external module R files.
/// P3 matches inline-module re-exports in main.R; is a no-op in module files.
fn build_roxygen_entries(spg: &Spg) -> Vec<(String, String)> {
    spg.nodes
        .iter()
        .filter(|n| n.visibility != Visibility::Private)
        .filter_map(|node| {
            let name = &node.name;
            match &node.payload {
                NodePayload::Function { params, returns } => {
                    let block = roxygen_function_block(params, returns);
                    if block.is_empty() {
                        return None;
                    }
                    let mut entries: Vec<(String, String)> = Vec::new();
                    entries.push((
                        format!("#' @export\n#' @method {} ", name),
                        format!("{}\n#' @export\n#' @method {} ", block, name),
                    ));
                    entries.push((
                        format!("#' @export\n{} <- function", name),
                        format!("{}\n#' @export\n{} <- function", block, name),
                    ));
                    if !node.module_path.is_empty() {
                        let mod_path = node.module_path.join("$");
                        entries.push((
                            format!("#' @export\n{} <- {}${}", name, mod_path, name),
                            format!("{}\n#' @export\n{} <- {}${}", block, name, mod_path, name),
                        ));
                    }
                    Some(entries)
                }
                NodePayload::Record { fields } => {
                    let block = roxygen_function_block(fields, name);
                    ctor_roxygen_entries(node, &block)
                }
                NodePayload::Alias { underlying, .. } => {
                    let params = [("x".to_string(), underlying.clone())];
                    let block = roxygen_function_block(&params, name);
                    ctor_roxygen_entries(node, &block)
                }
                NodePayload::Variable { type_str } => {
                    let block = roxygen_variable_block(type_str);
                    // A plain `let`'s own declaration is always backtick-quoted
                    // by the transpiler (`format_backtick`, unconditional for
                    // every `Lang::Let` binding) — `` `name` <- value `` — while
                    // the inline-module re-export line below is emitted as a
                    // literal, unquoted `name <- Module$name`. Quoting P1' here
                    // isn't just cosmetic: it also keeps the two patterns from
                    // overlapping (an unquoted P1' would be a substring of P3'
                    // and double-inject into the re-export line).
                    let mut entries = vec![(
                        format!("#' @export\n`{}` <-", name),
                        format!("{}\n#' @export\n`{}` <-", block, name),
                    )];
                    if !node.module_path.is_empty() {
                        let mod_path = node.module_path.join("$");
                        entries.push((
                            format!("#' @export\n{} <- {}${}", name, mod_path, name),
                            format!("{}\n#' @export\n{} <- {}${}", block, name, mod_path, name),
                        ));
                    }
                    Some(entries)
                }
                _ => None,
            }
        })
        .flatten()
        .collect()
}

/// Apply (pattern, replacement) pairs to `content`.
fn inject_roxygen_headers(content: String, entries: &[(String, String)]) -> String {
    if entries.is_empty() {
        return content;
    }
    let mut result = content;
    for (pattern, replacement) in entries {
        result = result.replace(pattern.as_str(), replacement.as_str());
    }
    result
}

/// Apply injection to every `R/*.R` file written as a side-effect during transpilation.
/// Skips the fixed generated files (std.R, generic_functions.R, types.R, main.R).
fn inject_roxygen_into_module_files(r_dir: &Path, entries: &[(String, String)]) {
    if entries.is_empty() {
        return;
    }
    const SKIP: &[&str] = &["std.R", "generic_functions.R", "types.R", "main.R"];
    let Ok(read_dir) = fs::read_dir(r_dir) else {
        return;
    };
    for dir_entry in read_dir.flatten() {
        let path = dir_entry.path();
        let Some(file_name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };
        if !file_name.ends_with(".R") || SKIP.contains(&file_name) {
            continue;
        }
        let Ok(content) = fs::read_to_string(&path) else {
            continue;
        };
        let injected = inject_roxygen_headers(content.clone(), entries);
        if injected != content {
            let _ = fs::write(&path, injected);
        }
    }
}

fn r_escape(value: &str) -> String {
    value
        .replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\r', "\\r")
        .replace('\n', "\\n")
}

fn r_literal(value: &Literal) -> String {
    match value {
        Literal::Int(value) => format!("{value}L"),
        Literal::Num(value) => value.to_string(),
        Literal::Char(value) => format!("\"{}\"", r_escape(value)),
        Literal::Bool(value) => {
            if *value {
                "TRUE".to_string()
            } else {
                "FALSE".to_string()
            }
        }
    }
}

fn r_range(range: &Range) -> String {
    let lo = range.lo.as_ref().map(r_literal).unwrap_or_else(|| "NULL".to_string());
    let lo_open = range.lo_open.unwrap_or(false);
    let hi = range.hi.as_ref().map(r_literal).unwrap_or_else(|| "NULL".to_string());
    let hi_open = range.hi_open.unwrap_or(false);
    format!(
        "list(lo = {}, lo_open = {}, hi = {}, hi_open = {})",
        lo,
        if lo_open { "TRUE" } else { "FALSE" },
        hi,
        if hi_open { "TRUE" } else { "FALSE" }
    )
}

fn r_enum(values: &[Literal]) -> Option<String> {
    if values.is_empty() {
        None
    } else {
        Some(format!(
            "c({})",
            values.iter().map(r_literal).collect::<Vec<_>>().join(", ")
        ))
    }
}

fn resolved_alias_node<'a>(schema: &'a typr_core::processes::schema::Schema, name: &str) -> Option<&'a Node> {
    let mut candidates = Vec::new();
    for (key, declaration) in &schema.types.0 {
        if key.rsplit("::").next() == Some(name) {
            candidates.push(&declaration.node);
        }
    }
    candidates.into_iter().find(|node| node.type_ != "ref")
}

fn r_refine(refine: &Refine) -> Option<String> {
    if let Some(value) = &refine.value {
        return Some(r_range(value));
    }
    refine.length.as_ref().map(r_range)
}

fn r_field(name: &str, node: &Node, schema: &typr_core::processes::schema::Schema) -> String {
    let type_name = if node.type_ == "ref" {
        node.name
            .as_deref()
            .unwrap_or(name)
            .rsplit("::")
            .next()
            .unwrap_or(name)
            .to_string()
    } else if !node.type_.is_empty() {
        node.type_.to_string()
    } else {
        name.to_string()
    };
    let mut parts = vec![format!("type = \"{}\"", r_escape(&type_name))];
    parts.push(format!("optional = {}", if node.optional { "TRUE" } else { "FALSE" }));
    if let Some(values) = &node.values {
        if let Some(enum_value) = r_enum(values) {
            parts.push(format!("enum = {enum_value}"));
        }
    }
    if node.type_ == "ref" {
        if let Some(alias_name) = node.name.as_deref().map(|n| n.rsplit("::").next().unwrap_or(n)) {
            if let Some(alias) = resolved_alias_node(schema, alias_name) {
                if !alias.type_.is_empty() {
                    parts.push(format!("base = \"{}\"", r_escape(alias.type_)));
                }
                if let Some(values) = &alias.values {
                    if let Some(enum_value) = r_enum(values) {
                        parts.push(format!("enum = {enum_value}"));
                    }
                }
                if let Some(refine) = &alias.refine {
                    if let Some(refine) = r_refine(refine) {
                        parts.push(format!("refine = {refine}"));
                    }
                }
            }
        }
    }
    if let Some(refine) = &node.refine {
        if let Some(refine) = r_refine(refine) {
            parts.push(format!("refine = {refine}"));
        }
    }
    if node.type_ == "array" {
        if let Some(of) = &node.of {
            parts.push(format!("of = {}", r_field("", of, schema)));
        }
    }
    format!("list({})", parts.join(", "))
}

fn single_file_source_hash(project_root: &Path, path: &Path) -> Result<String, String> {
    let bytes = fs::read(path).map_err(|error| format!("cannot read source file {}: {error}", path.display()))?;
    let relative = path
        .strip_prefix(project_root)
        .unwrap_or(path)
        .to_string_lossy()
        .replace('\\', "/");
    let relative = if relative.is_empty() {
        path.file_name()
            .unwrap_or_default()
            .to_string_lossy()
            .replace('\\', "/")
    } else {
        relative
    };
    let normalized = String::from_utf8_lossy(&bytes)
        .replace("\r\n", "\n")
        .as_bytes()
        .to_vec();
    let mut byte_stream = Vec::new();
    byte_stream.extend_from_slice(relative.as_bytes());
    byte_stream.push(b'\n');
    byte_stream.extend_from_slice(normalized.len().to_string().as_bytes());
    byte_stream.push(b'\n');
    byte_stream.extend_from_slice(&normalized);
    byte_stream.push(b'\n');
    Ok(format!("sha256:{}", crate::download::sha256_bytes(&byte_stream)))
}

fn source_hash(project_root: &Path, _files: &BTreeMap<String, u64>) -> Result<String, String> {
    let project_root = if project_root == Path::new(".") {
        std::env::current_dir().unwrap_or_else(|_| project_root.to_path_buf())
    } else {
        std::fs::canonicalize(project_root)
            .unwrap_or_else(|_| std::path::absolute(project_root).unwrap_or_else(|_| project_root.to_path_buf()))
    };
    fn collect_ty(dir: &Path, root: &Path, paths: &mut Vec<PathBuf>) {
        let Ok(entries) = fs::read_dir(dir) else {
            return;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_dir() {
                collect_ty(&path, root, paths);
            } else if path.extension().is_some_and(|ext| ext == "ty") {
                if let Ok(relative) = path.strip_prefix(root) {
                    paths.push(relative.to_path_buf());
                }
            }
        }
    }

    let typ_r = project_root.join("TypR");
    let mut paths = Vec::new();
    collect_ty(&typ_r, &project_root, &mut paths);
    paths.sort_by(|a, b| {
        let a_text = a.to_string_lossy().replace('\\', "/");
        let b_text = b.to_string_lossy().replace('\\', "/");
        let a_main = a_text == "TypR/main.ty";
        let b_main = b_text == "TypR/main.ty";
        b_main.cmp(&a_main).then_with(|| a_text.cmp(&b_text))
    });

    let mut byte_stream = Vec::new();
    for path in paths {
        let absolute = project_root.join(&path);
        let bytes =
            fs::read(&absolute).map_err(|error| format!("cannot read source file {}: {error}", path.display()))?;
        let relative = path.to_string_lossy().replace('\\', "/");
        let normalized = String::from_utf8_lossy(&bytes)
            .replace("\r\n", "\n")
            .as_bytes()
            .to_vec();
        byte_stream.extend_from_slice(relative.as_bytes());
        byte_stream.push(b'\n');
        byte_stream.extend_from_slice(normalized.len().to_string().as_bytes());
        byte_stream.push(b'\n');
        byte_stream.extend_from_slice(&normalized);
        byte_stream.push(b'\n');
    }
    Ok(format!("sha256:{}", crate::download::sha256_bytes(&byte_stream)))
}

/// The `.typr_registry` R source. `package` is `None` for a project that is not
/// an R package (contracts mode): its entries say `package = NA` and
/// `origin = "project"`, those of a package `origin = "package"`.
fn typr_registry_source(
    context: &Context,
    lang: &Lang,
    project_root: &Path,
    package: Option<&str>,
    source_files: &BTreeMap<String, u64>,
) -> String {
    let schema = export_schema(context, lang);
    let (package_r, origin) = match package {
        Some(package) => (format!("\"{}\"", r_escape(package)), "package"),
        None => ("NA_character_".to_string(), "project"),
    };
    let mut entries = Vec::new();
    for (name, mut declaration) in schema.types.0.clone() {
        if !declaration.exported {
            continue;
        }
        declaration.package = package.map(str::to_string);
        let name = name.rsplit("::").next().unwrap_or(&name).to_string();
        let constructor = declaration
            .generated
            .constructor
            .clone()
            .unwrap_or_else(|| name.to_string());
        let validator = declaration.generated.validator.clone();
        let coercer = declaration.generated.coercer.clone();
        let kind = declaration.kind;
        let mut fields = Vec::new();
        if let Some(record_fields) = &declaration.node.fields {
            for (field_name, field_node) in &record_fields.0 {
                fields.push(format!(
                    "{} = {}",
                    r_name_string(field_name),
                    r_field(field_name, field_node, &schema)
                ));
            }
        }
        let mut alias_parts = Vec::new();
        if declaration.kind == "alias" {
            if let Some(alias) = resolved_alias_node(&schema, &name) {
                if !alias.type_.is_empty() {
                    alias_parts.push(format!("base = \"{}\"", r_escape(alias.type_)));
                }
                if let Some(values) = &alias.values {
                    if let Some(enum_value) = r_enum(values) {
                        alias_parts.push(format!("enum = {enum_value}"));
                    }
                }
                if let Some(refine) = &alias.refine {
                    if let Some(refine) = r_refine(refine) {
                        alias_parts.push(format!("refine = {refine}"));
                    }
                }
            }
        }
        entries.push(format!(
            "{name} = list(name = \"{name}\", kind = \"{kind}\", package = {package_r}, origin = \"{origin}\", exported = TRUE, constructor = \"{constructor}\", validator = {validator}, coercer = {coercer}, fields = list({fields}){alias_suffix})",
            validator = validator.as_ref().map(|v| format!("\"{v}\"")).unwrap_or_else(|| "NULL".to_string()),
            coercer = coercer.as_ref().map(|v| format!("\"{v}\"")).unwrap_or_else(|| "NULL".to_string()),
            fields = fields.join(", "),
            alias_suffix = if alias_parts.is_empty() { String::new() } else { format!(", {}", alias_parts.join(", ")) },
        ));
    }
    let sources = source_hash(project_root, source_files).unwrap_or_else(|error| panic!("{error}"));
    format!(
        ".typr_registry <- list(\n  {}\n)\nattr(.typr_registry, \"generator\") <- list(compiler = \"{}\", schema_version = {}L, sources = \"sha256:{}\")\n",
        entries.join(",\n  "),
        env!("CARGO_PKG_VERSION"),
        typr_core::processes::schema::SCHEMA_VERSION,
        sources.strip_prefix("sha256:").unwrap_or(&sources)
    )
}

fn write_typr_registry(
    context: &Context,
    lang: &Lang,
    dir: &Path,
    package: &str,
    source_files: &BTreeMap<String, u64>,
) {
    let content = typr_registry_source(context, lang, dir.parent().unwrap_or(dir), Some(package), source_files);
    let _ = fs::write(dir.join("R").join("typr_registry.R"), content);
}

/// Contracts mode: write the one file of rfcs/0000-project-type-contracts.md.
fn write_type_contracts(type_checker: &TypeChecker, lang: &Lang, out: &Path, source_files: &BTreeMap<String, u64>) {
    let context = type_checker.get_context();
    let code: Vec<Lang> = type_checker.get_code().iter().cloned().collect();
    let types_r = crate::type_contracts::transpile_types(&code, &context);
    let root = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
    let registry_r = typr_registry_source(&context, lang, &root, None, source_files);
    let mut sources: Vec<String> = source_files
        .keys()
        .map(|p| {
            Path::new(p)
                .strip_prefix(&root)
                .unwrap_or(Path::new(p))
                .to_string_lossy()
                .replace('\\', "/")
        })
        .filter(|p| p.ends_with(".ty"))
        .collect();
    sources.sort();
    let content = crate::type_contracts::render(&types_r, &registry_r, &sources);
    let content = crate::format_r::format_r_code_cached(&content, Path::new(cache::CACHE_DIR));
    if let Some(parent) = out.parent() {
        if !parent.as_os_str().is_empty() {
            fs::create_dir_all(parent).expect("Cannot create the contracts file's directory");
        }
    }
    cache::write_if_changed(out, &content).expect("Cannot write the contracts file");
}

/// Every file directly under `dir`, with its bytes.
fn snapshot_dir(dir: &Path) -> Vec<(PathBuf, Vec<u8>)> {
    let mut files = Vec::new();
    if let Ok(entries) = fs::read_dir(dir) {
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_file() {
                if let Ok(bytes) = fs::read(&path) {
                    files.push((path, bytes));
                }
            }
        }
    }
    files
}

/// The files `--check` compares: `R/`, plus the contracts file wherever
/// `typr.toml` puts it.
fn snapshot_outputs(contracts_out: Option<&Path>) -> Vec<(PathBuf, Vec<u8>)> {
    let mut files = snapshot_dir(Path::new("R"));
    if let Some(out) = contracts_out {
        if !files.iter().any(|(p, _)| p == out) {
            if let Ok(bytes) = fs::read(out) {
                files.push((out.to_path_buf(), bytes));
            }
        }
    }
    files
}

pub fn build_project_check(no_incremental: bool, checked_mode: bool, strict_mode: bool, edge: bool, contracts: bool) {
    let contracts_out = contracts_output_or_exit(contracts);
    let before = snapshot_outputs(contracts_out.as_deref());

    build_project_impl(
        false,
        checked_mode,
        strict_mode,
        true,
        true,
        !no_incremental,
        edge,
        contracts_out.clone(),
    );

    let after = snapshot_outputs(contracts_out.as_deref());

    let mut differing = Vec::new();
    for (path, old) in &before {
        if after.iter().find(|(p, _)| p == path).map(|(_, new)| new) != Some(old) {
            differing.push(path.display().to_string());
        }
    }
    for (path, _) in &after {
        if !before.iter().any(|(p, _)| p == path) {
            differing.push(path.display().to_string());
        }
    }

    let old_sources = before
        .iter()
        .find(|(path, _)| path == &PathBuf::from("R/typr_registry.R"));
    let new_sources = after
        .iter()
        .find(|(path, _)| path == &PathBuf::from("R/typr_registry.R"));
    if let (Some((_, old)), Some((_, new))) = (old_sources, new_sources) {
        let source_marker = |bytes: &[u8]| {
            String::from_utf8_lossy(bytes)
                .lines()
                .find(|line| line.contains("sources = \"sha256:"))
                .map(str::to_owned)
        };
        if source_marker(old) != source_marker(new) {
            differing.push("sources changed".to_string());
        }
    }

    for (path, _) in &after {
        if !before.iter().any(|(p, _)| p == path) {
            let _ = fs::remove_file(path);
        }
    }
    for (path, old) in before {
        let _ = fs::write(path, old);
    }

    if !differing.is_empty() {
        for path in differing {
            eprintln!("typr build --check: {path} is out of date");
        }
        std::process::exit(1);
    }
}

/// The contracts file of the current project, or `None` for a package build;
/// a bad `[contracts] output` stops the command.
fn contracts_output_or_exit(forced: bool) -> Option<PathBuf> {
    crate::type_contracts::output_path(Path::new("."), forced).unwrap_or_else(|error| {
        eprintln!("error: {error}");
        std::process::exit(1);
    })
}

pub fn build_project(
    test_mode: bool,
    no_incremental: bool,
    checked_mode: bool,
    strict_mode: bool,
    edge: bool,
    contracts: bool,
) {
    // A test build exposes module members to testthat: that is a package build.
    let contracts_out = if test_mode {
        None
    } else {
        contracts_output_or_exit(contracts)
    };
    build_project_impl(
        test_mode,
        checked_mode,
        strict_mode,
        false,
        false,
        !no_incremental,
        edge,
        contracts_out,
    );
}

fn contains_test_block(lang: &Lang) -> bool {
    match lang {
        Lang::TestBlock { .. } => true,
        Lang::Lines { value, .. } | Lang::Scope { body: value, .. } | Lang::Module { body: value, .. } => {
            value.iter().any(contains_test_block)
        }
        _ => false,
    }
}

fn discover_test_modules(typ_r_dir: &Path) -> Result<Vec<String>, String> {
    let entries = fs::read_dir(typ_r_dir).map_err(|error| format!("Cannot read {}: {error}", typ_r_dir.display()))?;
    let mut modules = Vec::new();

    for entry in entries {
        let entry = entry.map_err(|error| format!("Cannot read an entry in {}: {error}", typ_r_dir.display()))?;
        if !entry
            .file_type()
            .map_err(|error| format!("Cannot inspect {}: {error}", entry.path().display()))?
            .is_file()
        {
            continue;
        }
        let path = entry.path();
        if path.extension().and_then(|ext| ext.to_str()) != Some("ty") {
            continue;
        }
        let module = path
            .file_stem()
            .and_then(|stem| stem.to_str())
            .ok_or_else(|| format!("Invalid TypR source filename: {}", path.display()))?;
        if module == "main" {
            continue;
        }

        let source = fs::read_to_string(&path).map_err(|error| format!("Cannot read {}: {error}", path.display()))?;
        let parsed = typr_core::processes::parsing::parse_from_string_with_errors(&source, &path.to_string_lossy());
        if contains_test_block(&parsed.ast) {
            modules.push(module.to_string());
        }
    }

    modules.sort();
    Ok(modules)
}

fn append_test_module_imports(lang: Lang, modules: &[String]) -> Lang {
    if modules.is_empty() {
        return lang;
    }

    let imports = modules.iter().map(|module| Lang::ModuleImport {
        value: module.clone(),
        help_data: HelpData::at("TypR/main.ty", 0, 0),
    });
    match lang {
        Lang::Lines { mut value, help_data } => {
            value.extend(imports);
            Lang::Lines { value, help_data }
        }
        other => Lang::Lines {
            value: std::iter::once(other).chain(imports).collect(),
            help_data: HelpData::at("TypR/main.ty", 0, 0),
        },
    }
}

fn build_project_impl(
    test_mode: bool,
    checked_mode: bool,
    strict_mode: bool,
    quiet: bool,
    skip_document: bool,
    incremental: bool,
    edge: bool,
    contracts_out: Option<PathBuf>,
) {
    enforce_r_constraint();
    let dir = PathBuf::from(".");
    // Contracts mode writes one file and runs no R: nothing to document.
    let skip_document = skip_document || contracts_out.is_some();
    let test_modules = if test_mode {
        match discover_test_modules(&dir.join("TypR")) {
            Ok(modules) => modules,
            Err(error) => {
                eprintln!("error: {error}");
                std::process::exit(1);
            }
        }
    } else {
        Vec::new()
    };

    // Whole-project short-circuit: when every source and generated file
    // still matches the manifest of the last successful build, there is
    // nothing to do. For a full build (with document step) we additionally
    // require that devtools::document succeeded at least once, so a project
    // only ever built via `typr run` still gets its NAMESPACE updated.
    // The manifest says nothing of an edge file still to be created.
    let edge_missing = edge && !is_generated_edge_file(&dir.join("R").join(EDGE_FILE));
    let output_missing = contracts_out.as_ref().is_some_and(|out| !out.is_file());
    // Test builds must rediscover unimported modules containing `Test`
    // blocks, including files added since the previous build.
    if incremental && !test_mode && !edge_missing && !output_missing {
        if let Some(manifest) = cache::load_manifest(&dir) {
            let document_done = skip_document || manifest.devtools_input_hash.is_some();
            if manifest.is_compatible(test_mode, checked_mode) && document_done && manifest.is_up_to_date(&dir) {
                if !quiet {
                    println!("Project up to date — nothing to rebuild.");
                }
                return;
            }
        }
    }

    let context = crate::standard_library::load_project_type_definitions(
        Path::new("."),
        Context::default()
            .set_environment(Environment::Project)
            .set_test_mode(test_mode)
            .set_checked_mode(checked_mode),
    );

    let step = Step::new("Parsing");
    let (mut lang, mut expansion_info) =
        parse_code_with_info(&PathBuf::from("TypR/main.ty"), context.get_environment());
    let contracts = crate::contracts::load(Path::new("."), context.get_environment());
    expansion_info.syntax_errors.extend(contracts.syntax_errors.clone());
    expansion_info.files.extend(contracts.files.iter().cloned());
    if test_mode {
        let extra_modules = test_modules
            .into_iter()
            .filter(|module| !expansion_info.module_hashes.contains_key(module))
            .collect::<Vec<_>>();
        if !extra_modules.is_empty() {
            lang = append_test_module_imports(lang, &extra_modules);
            let (expanded, extra_info) =
                crate::metaprogramming::metaprogrammation_with_info(lang, context.get_environment());
            lang = expanded;
            expansion_info.files.extend(extra_info.files);
            expansion_info.module_hashes.extend(extra_info.module_hashes);
            for (module, dependencies) in extra_info.deps {
                expansion_info.deps.entry(module).or_default().extend(dependencies);
            }
            expansion_info.syntax_errors.extend(extra_info.syntax_errors);
        }
    }
    if report_syntax_errors(std::mem::take(&mut expansion_info.syntax_errors)) {
        step.fail();
        std::process::exit(1);
    }
    step.done();

    // Per-module type-check cache: unchanged modules (same source + deps +
    // upstream context) are replayed from .typr_cache/modules/ instead of
    // being re-typed. See typr-core's module_cache for the replay semantics.
    // The program the contract is checked against: `TypR/` alone.
    let program = lang.clone();
    let lang = crate::contracts::weave(&contracts, lang);
    // A contract's types sit upstream of every module: their cache would not see it change.
    let module_store = if incremental && contracts.is_empty() {
        let store = cache::FsModuleStore::new(dir.join(cache::CACHE_DIR).join("modules"));
        typr_core::processes::type_checking::module_cache::install(
            Box::new(store.clone()),
            cache::module_cache_salt(test_mode, checked_mode),
            cache::combined_module_hashes(&expansion_info),
        );
        Some(store)
    } else {
        None
    };

    let step = Step::new("Type checking");
    let type_checker = TypeChecker::new(context.clone()).typing_no_panic(&lang);
    let contract_errors = crate::contracts::errors(&contracts, &program, &type_checker.get_context());
    let type_errors = type_checker.has_errors() || !contract_errors.is_empty();
    if type_errors {
        step.fail();
        type_checker.show_errors();
        crate::contracts::show(&contract_errors);
    } else {
        step.done();
    }

    if let Some(store) = &module_store {
        let (hits, misses) = typr_core::processes::type_checking::module_cache::uninstall();
        if !quiet && hits + misses > 0 {
            println!("  Modules: {} from cache, {} type-checked", hits, misses);
        }
        store.gc();
    }

    // Nothing is written for a program that does not type-check.
    if type_errors {
        std::process::exit(1);
    }
    warn_annotations(&type_checker.get_context(), &lang);

    // Build the SPG once, with the real package name/version, and reuse it
    // for both roxygen injection and the document step (which used to
    // re-parse and re-type-check the whole project a second time).
    let package = get_package_name().unwrap_or_else(|_| "unknown".to_string());
    let version = get_package_version().unwrap_or_else(|_| "0.0.0".to_string());
    let items: Vec<Lang> = type_checker.get_code().iter().cloned().collect();
    let spg = build_spg_from_items(&items, &package, &version, None);
    let roxygen_entries = build_roxygen_entries(&spg);

    if let Some(out) = &contracts_out {
        let step = Step::new("Writing the contracts file");
        write_type_contracts(&type_checker, &lang, out, &expansion_info.files);
        step.done();
        if incremental {
            let mut manifest = cache::BuildManifest::new(test_mode, checked_mode);
            manifest.source_hashes = expansion_info.files.clone();
            manifest.output_hashes = cache::collect_output_hashes(&dir);
            cache::save_manifest(&dir, &manifest);
        }
        if !quiet {
            println!("R contracts successfully generated in {}", out.display());
        }
        return;
    }

    let step = Step::new("Transpiling");
    typr_core::processes::transpiling::reset_include_stack();
    typr_core::processes::transpiling::reset_import_from_stack();
    let content = type_checker.clone().transpile();
    let content = inject_roxygen_headers(content, &roxygen_entries);
    inject_roxygen_into_module_files(&PathBuf::from("R"), &roxygen_entries);
    step.done();

    let (had_error, auto_defaults) = plan_r_names(&type_checker.get_context(), &content, &dir, strict_mode);
    if had_error {
        std::process::exit(1);
    }

    let step = Step::new("Writing R files");
    write_header(type_checker.get_context(), &dir, Environment::Project, &auto_defaults);
    write_to_r_lang(content, &PathBuf::from("R"), "main.R", context.get_environment());
    write_typr_registry(
        &type_checker.get_context(),
        &lang,
        &dir,
        &package,
        &expansion_info.files,
    );
    write_loader(&dir);
    step.done();
    write_edge_cases(&type_checker.get_context(), &lang, &dir.join("R"), edge);

    // Carry the last successful devtools run forward so the document step
    // can skip the R subprocess when its inputs did not change.
    let mut manifest = cache::BuildManifest::new(test_mode, checked_mode);
    manifest.source_hashes = expansion_info.files.clone();
    if let Some(previous) = cache::load_manifest(&dir) {
        if previous.is_compatible(test_mode, checked_mode) {
            manifest.devtools_input_hash = previous.devtools_input_hash;
        }
    }

    if !skip_document {
        let manifest_ref = if incremental { Some(&mut manifest) } else { None };
        document_from_spg(&spg, quiet, manifest_ref);
    }

    if incremental {
        manifest.output_hashes = cache::collect_output_hashes(&dir);
        cache::save_manifest(&dir, &manifest);
    }

    if !quiet {
        println!("R code successfully generated in the R/ folder");
    }
}

/// A single-file test build compiles the file outside any module, so its
/// `Test` blocks get no `M$.test_<name>` preamble. Inside a project, the
/// resulting `tests/testthat/test-<file>.R` would overwrite the project build's
/// and `devtools::test()` (which loads the package from `R/`) would then not
/// find the module's non-method members (`default()`, `right`, …).
fn refuse_file_test_build_in_project(dir: &Path, path: &Path) -> Result<(), String> {
    if dir.join("TypR").join("main.ty").is_file() && dir.join("DESCRIPTION").is_file() {
        return Err(format!(
            "`typr build --test {}` compiles a single file outside the project's modules and would \
             overwrite tests/testthat/ with test files that cannot see the module's members.\n\
             In a project, run `typr test` (or `typr build --test` with no file) instead.",
            path.display()
        ));
    }
    Ok(())
}

pub fn build_file(path: &Path, test_mode: bool, checked_mode: bool, strict_mode: bool, edge: bool) {
    let dir = PathBuf::from(".");
    if test_mode {
        if let Err(message) = refuse_file_test_build_in_project(&dir, path) {
            eprintln!("error: {message}");
            std::process::exit(1);
        }
    }
    write_std_for_type_checking(&dir);

    let step = Step::new("Parsing");
    let (lang, syntax_errors) = parse_code(path, Environment::StandAlone);
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();

    let context = crate::standard_library::load_project_type_definitions(
        Path::new("."),
        Context::default()
            .set_test_mode(test_mode)
            .set_checked_mode(checked_mode),
    );

    let step = Step::new("Type checking");
    let type_checker = TypeChecker::new(context.clone()).typing_no_panic(&lang);
    if type_checker.has_errors() {
        step.fail();
        type_checker.show_errors();
        std::process::exit(1);
    }
    step.done();
    warn_annotations(&type_checker.get_context(), &lang);

    let r_file_name = path.file_name().unwrap().to_str().unwrap().replace(".ty", ".R");

    let step = Step::new("Transpiling");
    let content = type_checker.clone().transpile();
    step.done();

    let (had_error, auto_defaults) = plan_r_names(&type_checker.get_context(), &content, &dir, strict_mode);
    if had_error {
        std::process::exit(1);
    }

    let step = Step::new("Writing R files");
    write_header(
        type_checker.get_context(),
        &dir,
        Environment::StandAlone,
        &auto_defaults,
    );
    write_to_r_lang(content, &dir, &r_file_name, context.get_environment());
    step.done();
    write_edge_cases(&type_checker.get_context(), &lang, &dir, edge);

    println!("Generated R code: {:?}", dir.join(&r_file_name));
}

/// Wraps an R expression string with Rprof sampling and prints a summary table.
fn rprof_wrap(r_body: &str) -> String {
    format!(
        concat!(
            "prof_file <- tempfile(fileext = '.Rprof'); ",
            "Rprof(prof_file, interval = 0.01, memory.profiling = FALSE); ",
            "{body}; ",
            "Rprof(NULL); ",
            "p <- tryCatch(summaryRprof(prof_file), error = function(e) NULL); ",
            "if (is.null(p) || nrow(p$by.self) == 0L) {{ ",
            "  cat('\\n[profile] No data collected (program ran too fast).\\n') ",
            "}} else {{ ",
            "  cat('\\n=== TypR Profile: top functions by self time ===\\n'); ",
            "  by_self <- p$by.self[order(-p$by.self$self.time), , drop = FALSE]; ",
            "  print(head(by_self, 30)); ",
            "  cat(sprintf('\\nTotal sampled time: %.3f s  (interval = 10 ms)\\n', ",
            "              p$sampling.interval * nrow(p$by.self))) ",
            "}}"
        ),
        body = r_body
    )
}

pub fn run_in_project(profile: bool, checked_mode: bool, strict_mode: bool) {
    // `typr run` executes the program through load_module(): a full build.
    build_project_impl(false, checked_mode, strict_mode, true, true, true, false, None);
    // Use the TypR loader instead of devtools to respect module encapsulation.
    // Top-level code in main.ty already runs as a side effect of sourcing it
    // (sys.source() inside load_module()). The `module Main { @pub let main
    // <- fn() {...} }` convention is optional: if it's present we call it as
    // the entry point, but a plain main.ty with top-level statements works
    // out of the box with no boilerplate required.
    let base_command = concat!(
        "source('load_module.R'); ",
        "modules <- load_module('.'); ",
        "if (exists('Main', envir = modules, inherits = FALSE)) { ",
        "  .typr_main_env <- get('Main', envir = modules); ",
        "  if (is.environment(.typr_main_env) && ",
        "      exists('main', envir = .typr_main_env, inherits = FALSE)) { ",
        "    .typr_main_fn <- get('main', envir = .typr_main_env); ",
        "    if (is.function(.typr_main_fn)) invisible(.typr_main_fn()); ",
        "  } ",
        "}"
    );
    let r_command = if profile {
        rprof_wrap(base_command)
    } else {
        base_command.to_string()
    };
    let step = Step::new("Running");
    match crate::toolchain::current_env()
        .rscript_eval(&r_command)
        .command()
        .output()
    {
        Ok(output) => {
            let stdout = String::from_utf8_lossy(&output.stdout);
            let stderr = String::from_utf8_lossy(&output.stderr);
            if output.status.success() {
                step.clear();
                if !stdout.is_empty() {
                    print!("{}", stdout);
                }
            } else {
                step.fail();
                eprintln!("Error (code {}):\n{}", output.status, stderr);
                if !stdout.is_empty() {
                    print!("{}", stdout);
                }
                std::process::exit(1);
            }
        }
        Err(e) => {
            step.fail();
            eprintln!("Failed to execute command: {}", e);
        }
    }
}

fn strip_shebang(content: &str) -> &str {
    if content.starts_with("#!") {
        content.find('\n').map_or("", |i| &content[i + 1..])
    } else {
        content
    }
}

// run the file normally
pub fn run_file(path: &Path) {
    run_file_impl(path, false, false, false, false);
}

/// run the file while keeping the generated
/// R files (app.R, std.R, types.R, generic_functions.R)
#[allow(non_snake_case)]
pub fn run_file_keep_R_files(path: &Path, profile: bool, checked_mode: bool, strict_mode: bool) {
    run_file_impl(path, true, profile, checked_mode, strict_mode);
}

/// RAII guard that removes a temporary directory when dropped.
struct TempDirGuard {
    path: Option<PathBuf>,
}

impl TempDirGuard {
    fn new(path: Option<PathBuf>) -> Self {
        Self { path }
    }

    /// Drop the guard (clean up temp dir) and terminate.
    fn fail(self) -> ! {
        let _ = self;
        std::process::exit(1);
    }
}

impl Drop for TempDirGuard {
    fn drop(&mut self) {
        if let Some(path) = self.path.take() {
            let _ = fs::remove_dir_all(&path);
        }
    }
}

// @explore
fn run_file_impl(path: &Path, keep_files: bool, profile: bool, checked_mode: bool, strict_mode: bool) {
    let step = Step::new("Parsing");
    let content = get_content(path);
    let file_name = path.to_str().unwrap().to_string();
    let (lang, syntax_errors) = parse_code_from_str(&content, &file_name, Environment::StandAlone);
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();

    let step = Step::new("Type checking");
    let work_dir = get_working_directory(keep_files);
    let guard = TempDirGuard::new(if keep_files { None } else { Some(work_dir.clone()) });
    write_std_for_type_checking(&work_dir);
    let context = crate::standard_library::load_project_type_definitions(
        Path::new("."),
        Context::default().set_checked_mode(checked_mode),
    );
    let type_checker = TypeChecker::new(context.clone()).typing_no_panic(&lang);
    if type_checker.has_errors() {
        step.fail();
        type_checker.show_errors();
        guard.fail();
    }
    step.done();
    warn_annotations(&type_checker.get_context(), &lang);

    let step = Step::new("Transpiling");
    let stem = path.file_stem().and_then(|s| s.to_str()).unwrap_or("script");
    let r_file_name = format!("{}.R", stem);

    // Change CWD to work_dir before transpiling so that write_output_file
    // (used for external module .R files) writes relative to work_dir,
    // matching where Rscript will look for source() calls.
    if !keep_files {
        if let Err(e) = std::env::set_current_dir(&work_dir) {
            eprintln!("Cannot set working directory: {}", e);
            guard.fail();
        }
    }
    let r_content = type_checker.clone().transpile();
    step.done();

    let step = Step::new("Writing R files");
    let (had_error, auto_defaults) = plan_r_names(&type_checker.get_context(), &r_content, &work_dir, strict_mode);
    if had_error {
        guard.fail();
    }
    write_header(
        type_checker.get_context(),
        &work_dir,
        Environment::StandAlone,
        &auto_defaults,
    );
    write_to_r_lang(r_content, &work_dir, &r_file_name, context.get_environment());
    step.done();

    let step = Step::new("Running");
    let r_path = work_dir.join(&r_file_name);
    let result = run_script(profile, &work_dir, r_path);

    match result {
        Ok(output) => {
            let stdout = String::from_utf8_lossy(&output.stdout);
            let stderr = String::from_utf8_lossy(&output.stderr);
            if output.status.success() {
                step.clear();
                if !stdout.is_empty() {
                    print!("{}", stdout);
                }
            } else {
                step.fail();
                eprintln!("Error (code {}):\n{}", output.status, stderr);
                if !stdout.is_empty() {
                    print!("{}", stdout);
                }
                guard.fail();
            }
        }
        Err(e) => {
            step.fail();
            eprintln!("{}", run_script_error(&e));
        }
    }
}

fn run_script_error(error: &std::io::Error) -> String {
    let message = format!("Failed to execute Rscript: {error}");
    if error.kind() == std::io::ErrorKind::NotFound {
        format!("{message}\nPlease install R with `typr setup-r`.")
    } else {
        message
    }
}

fn get_working_directory(keep_files: bool) -> PathBuf {
    let work_dir = if keep_files {
        PathBuf::from(".")
    } else {
        let tmp = std::env::temp_dir().join(format!("typr_{}", std::process::id()));
        fs::create_dir_all(&tmp).unwrap();
        tmp
    };
    work_dir
}

fn get_content(path: &Path) -> String {
    let raw = fs::read_to_string(path).unwrap_or_else(|e| {
        eprintln!("Cannot read {:?}: {}", path, e);
        std::process::exit(1);
    });
    let content = strip_shebang(&raw);
    content.to_string()
}

fn run_script(profile: bool, work_dir: &PathBuf, r_path: PathBuf) -> Result<std::process::Output, std::io::Error> {
    if profile {
        let r_path_str = r_path.to_str().unwrap_or("script.R");
        let profile_script = format!(
            r#"
prof_file <- tempfile(fileext = ".Rprof")
Rprof(prof_file, interval = 0.005, memory.profiling = FALSE)
source({r_path_str:?})
Rprof(NULL)
p <- tryCatch(summaryRprof(prof_file), error = function(e) NULL)
if (is.null(p) || nrow(p$by.self) == 0L) {{
  cat("\n[profile] No data collected (program too fast or no R activity sampled).\n")
}} else {{
  cat("\n=== TypR Profile: top functions by self time ===\n")
  by_self <- p$by.self[order(-p$by.self$self.time), , drop = FALSE]
  print(head(by_self, 30))
  total <- p$sampling.interval * sum(p$by.self$self.time / p$sampling.interval)
  cat(sprintf("\nTotal sampled time: %.3f s  (interval = %.0f ms)\n",
              p$sampling.interval * nrow(p$by.self), p$sampling.interval * 1000))
}}
"#,
            r_path_str = r_path_str
        );
        crate::toolchain::project_env(work_dir)
            .rscript_eval(&profile_script)
            .command()
            .current_dir(work_dir)
            .output()
    } else {
        crate::toolchain::project_env(work_dir)
            .rscript_file(&r_path)
            .command()
            .current_dir(work_dir)
            .output()
    }
}

fn write_context_json(context: &Context, output_dir: &Path) {
    let json = serde_json::to_string_pretty(context).expect("Failed to serialize context to JSON");
    let path = output_dir.join("context.json");
    let mut file = File::create(&path).expect("Failed to create context.json");
    file.write_all(json.as_bytes()).expect("Failed to write context.json");
}

pub fn test(profile: bool) {
    build_project(true, false, false, false, false, false);
    // Load modules in test mode so @testable members are accessible in test files.
    // Then delegate test discovery to devtools::test().
    let base_command = concat!(
        "source('load_module.R'); ",
        "modules <- load_module('.', test = TRUE); ",
        "devtools::test()"
    );
    let r_command = if profile {
        rprof_wrap(base_command)
    } else {
        base_command.to_string()
    };

    println!("Execution of: R -e \"{}\"", r_command);

    let output = crate::toolchain::current_env().r_eval(&r_command).command().output();

    match output {
        Ok(output) => {
            if output.status.success() {
                if !output.stdout.is_empty() {
                    println!("\n{}", String::from_utf8_lossy(&output.stdout));
                }
            } else {
                eprintln!("Error while running tests");
                if !output.stderr.is_empty() {
                    eprintln!("\n{}", String::from_utf8_lossy(&output.stderr));
                }
                std::process::exit(1);
            }
        }
        Err(e) => {
            eprintln!("Error while executing R command: {}", e);
            eprintln!("Make sure devtools is installed");
            std::process::exit(1);
        }
    }
}

pub fn get_package_name() -> Result<String, String> {
    let description_path = PathBuf::from("DESCRIPTION");

    if !description_path.exists() {
        return Err("DESCRIPTION file not found. Are you at the project root?".to_string());
    }

    let content =
        fs::read_to_string(&description_path).map_err(|e| format!("Error reading file DESCRIPTION: {}", e))?;

    for line in content.lines() {
        if line.starts_with("Package:") {
            let package_name = line.replace("Package:", "").trim().to_string();
            return Ok(package_name);
        }
    }

    Err("Package name not found in the DESCRIPTION file".to_string())
}

pub fn get_package_version() -> Result<String, String> {
    let description_path = PathBuf::from("DESCRIPTION");

    if !description_path.exists() {
        return Err("DESCRIPTION file not found. Are you at the project root?".to_string());
    }

    let content =
        fs::read_to_string(&description_path).map_err(|e| format!("Error reading file DESCRIPTION: {}", e))?;

    for line in content.lines() {
        if line.starts_with("Version:") {
            return Ok(line.replace("Version:", "").trim().to_string());
        }
    }

    Err("Version not found in the DESCRIPTION file".to_string())
}

/// Generate a Semantic Package Graph (`spg.json`) from the current project.
pub fn generate_spg(output: Option<PathBuf>) {
    let context = Context::default().set_environment(Environment::Project);

    let step = Step::new("Parsing");
    let (lang, syntax_errors) = parse_code(&PathBuf::from("TypR/main.ty"), context.get_environment());
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();

    let step = Step::new("Type checking");
    let type_checker = TypeChecker::new(context).typing_no_panic(&lang);
    if type_checker.has_errors() {
        step.fail();
        type_checker.show_errors();
    } else {
        step.done();
    }

    let package = get_package_name().unwrap_or_else(|_| "unknown".to_string());
    let version = get_package_version().unwrap_or_else(|_| "0.0.0".to_string());

    let step = Step::new("Building semantic graph");
    let typed_items: Vec<Lang> = type_checker.get_code().iter().cloned().collect();
    let spg = build_spg_from_items(&typed_items, &package, &version, None);
    step.done();

    let out_path = output.unwrap_or_else(|| PathBuf::from("spg.json"));
    let json = serde_json::to_string_pretty(&spg).expect("Failed to serialize SPG");
    let mut file = File::create(&out_path).expect("Failed to create SPG output file");
    file.write_all(json.as_bytes()).expect("Failed to write SPG file");
    println!("Semantic graph written to {:?}", out_path);
}

/// Run `cmd` (a uvr/R subprocess), streaming nothing but reporting failures.
/// Returns `true` on success.
fn run_cmd(cmd: &crate::toolchain::Cmd, dir: Option<&Path>) -> bool {
    let mut command = cmd.command();
    if let Some(dir) = dir {
        command.current_dir(dir);
    }
    match command.output() {
        Ok(output) if output.status.success() => {
            if !output.stdout.is_empty() {
                println!("\n{}", String::from_utf8_lossy(&output.stdout));
            }
            true
        }
        Ok(output) => {
            if !output.stderr.is_empty() {
                eprintln!("\n{}", String::from_utf8_lossy(&output.stderr));
            }
            false
        }
        Err(e) => {
            eprintln!("Error executing `{}`: {}", cmd.program, e);
            false
        }
    }
}

/// R packages every uvr project of ours needs as dev-dependencies.
pub const UVR_DEV_PACKAGES: [&str; 3] = ["devtools", "testthat", "usethis"];

/// `typr new`: set up the uvr environment. A missing uvr is not fatal — the
/// project exists either way — but is reported with what to run later.
pub fn uvr_init(name: &str, project_path: &Path) {
    use crate::toolchain;
    if let Err(msg) = toolchain::require_r(None).and_then(|_| toolchain::require_uvr()) {
        eprintln!(
            "Warning: {}\nThe project was created without a uvr environment; \
                   run `uvr init --here {}` once uvr is installed.",
            msg, name
        );
        return;
    }
    println!("Initializing uvr...");
    if !run_cmd(&toolchain::init(name, false), Some(project_path)) {
        eprintln!(
            "Warning: `uvr init` failed; run it yourself in '{}'.",
            project_path.display()
        );
        return;
    }
    let dev: Vec<String> = UVR_DEV_PACKAGES.iter().map(|p| p.to_string()).collect();
    println!("Installing dev dependencies: {}", dev.join(", "));
    if run_cmd(&toolchain::add_packages(&dev, true), Some(project_path)) {
        println!("uvr initialized successfully!");
    } else {
        eprintln!(
            "Warning: could not install the dev dependencies; run `uvr add --dev {}`.",
            dev.join(" ")
        );
    }
}

/// The current project's uvr environment, or exit with a hint: every package
/// installation goes through uvr.
fn require_uvr_project() {
    if let Err(msg) = crate::toolchain::require_r(None).and_then(|_| crate::toolchain::require_uvr()) {
        eprintln!("Error: {}", msg);
        std::process::exit(1);
    }
    if crate::toolchain::current_env().root().is_none() {
        eprintln!("Error: no `uvr.toml` found. Run `uvr init --here <name>` in the project first.");
        std::process::exit(1);
    }
}

pub fn pkg_install(packages: Option<&[String]>) {
    match packages {
        Some(pkgs) if !pkgs.is_empty() => use_packages(pkgs),
        _ => {
            println!("Installing the local package...");

            let current_dir = match std::env::current_dir() {
                Ok(dir) => dir,
                Err(e) => {
                    eprintln!("Error obtaining current directory: {}", e);
                    std::process::exit(1);
                }
            };

            let project_path = r_path(&current_dir);
            let r_command = format!("devtools::install_local('{}')", project_path);
            println!("Executing: R -e \"{}\"", r_command);

            let output = crate::toolchain::current_env().r_eval(&r_command).command().output();

            match output {
                Ok(output) => {
                    if output.status.success() {
                        println!("Package installed successfully!");

                        if !output.stdout.is_empty() {
                            println!("\n{}", String::from_utf8_lossy(&output.stdout));
                        }
                    } else {
                        eprintln!("Error during package installation");
                        if !output.stderr.is_empty() {
                            eprintln!("\n{}", String::from_utf8_lossy(&output.stderr));
                        }

                        std::process::exit(1);
                    }
                }
                Err(e) => {
                    eprintln!("Error executing command R: {}", e);
                    eprintln!("Make sure that R and devtools are installed.");
                    std::process::exit(1);
                }
            }
        }
    }
}

pub fn pkg_uninstall() {
    println!("Uninstalling the package...");

    let package_name = match get_package_name() {
        Ok(name) => name,
        Err(e) => {
            eprintln!("Error: {}", e);
            std::process::exit(1);
        }
    };

    println!("Uninstalling the package '{}'...", package_name);
    let r_command = format!("remove.packages('{}')", package_name);
    println!("Executing: R -e \"{}\"", r_command);

    let output = crate::toolchain::current_env().r_eval(&r_command).command().output();

    match output {
        Ok(output) => {
            if output.status.success() {
                println!("Package '{}' successfully uninstalled!", package_name);

                if !output.stdout.is_empty() {
                    println!("\n{}", String::from_utf8_lossy(&output.stdout));
                }
            } else {
                eprintln!(
                    "Note: The package '{}' may not have been installed or an error may have occurred",
                    package_name
                );

                if !output.stderr.is_empty() {
                    eprintln!("\n{}", String::from_utf8_lossy(&output.stderr));
                }
            }
        }
        Err(e) => {
            eprintln!("Error executing command R: {}", e);
            eprintln!("Make sure that R is installed.");
            std::process::exit(1);
        }
    }
}

pub fn document() {
    document_impl(false);
}

pub fn pkgdown() {
    document_impl(true);

    let step = Step::new("Building pkgdown site");
    let current_dir = match std::env::current_dir() {
        Ok(dir) => dir,
        Err(e) => {
            eprintln!("Error obtaining current directory: {}", e);
            std::process::exit(1);
        }
    };
    let project_path = r_path(&current_dir);
    let r_command = format!("pkgdown::build_site('{}')", project_path);
    let output = crate::toolchain::current_env().r_eval(&r_command).command().output();
    match output {
        Ok(out) if out.status.success() => {
            step.done();
            println!("  pkgdown site written to docs/");
        }
        Ok(out) => {
            step.fail();
            eprintln!("Error building pkgdown site.");
            if !out.stderr.is_empty() {
                eprintln!("{}", String::from_utf8_lossy(&out.stderr));
            }
            std::process::exit(1);
        }
        Err(_) => {
            step.fail();
            eprintln!("R not found — cannot build pkgdown site.");
            std::process::exit(1);
        }
    }
}

fn document_impl(quiet: bool) {
    // Step 1: Parse + type-check the project to build the SPG. Load the
    // pinned package definitions (`typr.lock`) like `check`/`build` do, so
    // the documented types match what those commands see.
    let context = crate::standard_library::load_project_type_definitions(
        Path::new("."),
        Context::default().set_environment(Environment::Project),
    );

    let step = Step::new("Parsing");
    let (lang, syntax_errors) = parse_code(&PathBuf::from("TypR/main.ty"), context.get_environment());
    if report_syntax_errors(syntax_errors) {
        step.fail();
        std::process::exit(1);
    }
    step.done();

    let step = Step::new("Type checking");
    let type_checker = TypeChecker::new(context).typing_no_panic(&lang);
    if type_checker.has_errors() {
        step.fail();
        type_checker.show_errors();
        std::process::exit(1);
    }
    step.done();

    let package = get_package_name().unwrap_or_else(|_| "unknown".to_string());
    let version = get_package_version().unwrap_or_else(|_| "0.0.0".to_string());
    let items: Vec<Lang> = type_checker.get_code().iter().cloned().collect();

    let step = Step::new("Building semantic graph");
    let spg = build_spg_from_items(&items, &package, &version, None);
    step.done();

    // No manifest: an explicit `typr document` always runs devtools.
    document_from_spg(&spg, quiet, None);
}

/// The document pipeline from an already-built SPG: .Rd generation,
/// vignettes, then NAMESPACE/Collate via devtools. `typr build` calls this
/// with its own SPG (avoiding a second parse + type-check of the project)
/// and with the build manifest, which lets the devtools subprocess be
/// skipped when its inputs are unchanged since the last successful run.
fn document_from_spg(spg: &Spg, quiet: bool, manifest: Option<&mut cache::BuildManifest>) {
    // Step 2: Ensure man/ directory exists.
    let man_dir = PathBuf::from("man");
    if let Err(e) = fs::create_dir_all(&man_dir) {
        eprintln!("Error creating man/ directory: {}", e);
        std::process::exit(1);
    }

    // Step 3: Generate .Rd files from the SPG.
    let step = Step::new("Generating .Rd files");
    match crate::rd_renderer::generate_rd_files(spg, &man_dir) {
        Ok(count) => {
            step.done();
            if !quiet {
                println!("  {} .Rd file(s) written to man/", count);
            }
        }
        Err(e) => {
            step.fail();
            eprintln!("Error writing .Rd files: {}", e);
            std::process::exit(1);
        }
    }

    // Step 4: Generate SPG fragments and inject into vignette templates.
    let fragments_dir = PathBuf::from(".vignettes/spg_fragments");
    let vignettes_dir = PathBuf::from("vignettes");
    let compiled_dir = vignettes_dir.join("compiled");

    let step = Step::new("Generating vignette fragments");
    match crate::vignette_renderer::generate_spg_fragments(spg, &fragments_dir) {
        Ok(()) => step.done(),
        Err(e) => {
            step.fail();
            if !quiet {
                eprintln!("Warning: failed to write SPG fragments: {}", e);
            }
        }
    }

    let step = Step::new("Compiling vignette templates");
    match crate::vignette_renderer::process_vignette_templates(&fragments_dir, &vignettes_dir, &compiled_dir) {
        Ok(count) => {
            step.done();
            if !quiet && count > 0 {
                println!("  {} vignette(s) compiled to vignettes/compiled/", count);
            }
        }
        Err(e) => {
            step.fail();
            if !quiet {
                eprintln!("Warning: vignette template processing failed: {}", e);
            }
        }
    }

    // Step 5: Update NAMESPACE and Collate via devtools (skipping Rd generation
    // so our SPG-generated files are not overwritten).
    update_namespace(quiet, manifest);
}

/// Format a path for embedding in a single-quoted R string literal.
///
/// R accepts forward slashes as path separators on every platform,
/// Windows included — while backslashes in a Windows absolute path are
/// read by R's parser as escape sequences (`\U` starts a unicode
/// escape, which aborts commands like `devtools::install_local()`).
/// Converting to forward slashes is the standard fix and is a no-op on
/// Unix paths, which contain no backslashes.
fn r_path(p: &std::path::Path) -> String {
    p.to_string_lossy().replace('\\', "/")
}

/// Run `devtools::document(roclets = c('collate', 'namespace'))`. When a
/// build manifest is provided and the inputs of that run (`R/*.R` +
/// `DESCRIPTION`) hash to the same value as the last successful run, the R
/// subprocess is skipped entirely.
fn update_namespace(quiet: bool, manifest: Option<&mut cache::BuildManifest>) {
    let step = Step::new("Updating NAMESPACE");
    let input_hash = cache::devtools_input_hash(Path::new("."));
    if let Some(m) = &manifest {
        if input_hash.is_some() && m.devtools_input_hash == input_hash && Path::new("NAMESPACE").exists() {
            step.done();
            if !quiet {
                println!("  NAMESPACE up to date — devtools::document skipped");
            }
            return;
        }
    }
    let current_dir = match std::env::current_dir() {
        Ok(dir) => dir,
        Err(e) => {
            eprintln!("Error obtaining current directory: {}", e);
            std::process::exit(1);
        }
    };
    let project_path = r_path(&current_dir);
    let r_command = format!(
        "devtools::document('{}', roclets = c('collate', 'namespace'))",
        project_path
    );
    let output = crate::toolchain::current_env().r_eval(&r_command).command().output();
    match output {
        Ok(out) if out.status.success() => {
            step.done();
            if let Some(m) = manifest {
                m.devtools_input_hash = input_hash;
            }
        }
        Ok(out) => {
            // devtools is optional; NAMESPACE may be stale but Rd files are ready.
            step.fail();
            if !quiet {
                eprintln!("Warning: NAMESPACE update failed (devtools/roxygen2 may not be installed).");
                // R routes progress messages to stderr and errors to stdout — show both.
                if !out.stdout.is_empty() {
                    eprintln!("{}", String::from_utf8_lossy(&out.stdout));
                }
                if !out.stderr.is_empty() {
                    eprintln!("{}", String::from_utf8_lossy(&out.stderr));
                }
            }
        }
        Err(_) => {
            step.fail();
            if !quiet {
                eprintln!("Warning: R not found — NAMESPACE not updated.");
            }
        }
    }
}

pub fn use_package(package_name: &str) {
    use_packages(&[package_name.to_string()]);
}

/// Declare R packages in both places: installed through uvr (`uvr.toml`,
/// `uvr.lock`, `.uvr/library`) and listed in `DESCRIPTION` `Imports`.
pub fn use_packages(packages: &[String]) {
    require_uvr_project();

    println!(
        "Adding {} as dependenc{}...",
        packages.join(", "),
        if packages.len() == 1 { "y" } else { "ies" }
    );
    if !run_cmd(&crate::toolchain::add_packages(packages, false), None) {
        eprintln!("Error: `uvr add` failed");
        std::process::exit(1);
    }

    let env = crate::toolchain::current_env();
    for package_name in packages {
        let r_command = format!("usethis::use_package('{}')", package_name);
        println!("Execution of: R -e \"{}\"", r_command);
        if !run_cmd(&env.r_eval(&r_command), None) {
            eprintln!("Error adding package '{}' to DESCRIPTION", package_name);
            eprintln!("Make sure that usethis is installed (`uvr add --dev usethis`).");
            std::process::exit(1);
        }
        println!("Package '{}' successfully added to dependencies!", package_name);
    }
}

pub fn load() {
    let r_command = "devtools::load_all('.')".to_string();

    println!("Execution of: R -e \"{}\"", r_command);

    let output = crate::toolchain::current_env().r_eval(&r_command).command().output();

    match output {
        Ok(output) => {
            if output.status.success() {
                println!("Elements loaded with success!");
                if !output.stdout.is_empty() {
                    println!("\n{}", String::from_utf8_lossy(&output.stdout));
                }
            } else {
                eprintln!("Error while loading elements");
                if !output.stderr.is_empty() {
                    eprintln!("\n{}", String::from_utf8_lossy(&output.stderr));
                }

                std::process::exit(1);
            }
        }
        Err(e) => {
            eprintln!("Error while executing R command: {}", e);
            eprintln!("Make sure devtools is installed");
            std::process::exit(1);
        }
    }
}

pub fn cran() {
    let r_command = "devtools::check()".to_string();
    println!("Execution of: R -e \"{}\"", r_command);

    let output = crate::toolchain::current_env().r_eval(&r_command).command().output();

    match output {
        Ok(output) => {
            if output.status.success() {
                println!("Checks passed with success!");
                if !output.stdout.is_empty() {
                    println!("\n{}", String::from_utf8_lossy(&output.stdout));
                }
            } else {
                eprintln!("Error while checking the project");
                if !output.stderr.is_empty() {
                    eprintln!("\n{}", String::from_utf8_lossy(&output.stderr));
                }

                std::process::exit(1);
            }
        }
        Err(e) => {
            eprintln!("Error while executing R command: {}", e);
            eprintln!("Make sure devtools is installed");
            std::process::exit(1);
        }
    }
}

pub fn clean() {
    let folder = Path::new(".");
    if folder.is_dir() {
        for entry_result in fs::read_dir(folder).unwrap() {
            let entry = entry_result.unwrap();
            let path = entry.path();
            if let Some(file_name) = path.file_name() {
                if let Some(str_name) = file_name.to_str() {
                    if str_name.starts_with(".") && path.is_file() {
                        let _ = fs::remove_file(&path);
                    }
                }
            }
        }
    };
    let _ = fs::remove_dir_all(cache::CACHE_DIR);
}

#[cfg(test)]
mod roxygen_injection_tests {
    use super::*;
    use typr_core::processes::spg::model::Node;
    use typr_core::processes::spg::model::NodeKind;

    fn variable_node(name: &str, module_path: &[&str], type_str: &str) -> Node {
        Node {
            id: Node::make_id(
                &NodeKind::Variable,
                &module_path.iter().map(|s| s.to_string()).collect::<Vec<_>>(),
                name,
            ),
            kind: NodeKind::Variable,
            name: name.to_string(),
            module_path: module_path.iter().map(|s| s.to_string()).collect(),
            visibility: Visibility::Export,
            doc: None,
            source: None,
            payload: NodePayload::Variable {
                type_str: type_str.to_string(),
            },
            meta: None,
        }
    }

    /// A top-level plain `let` is always backtick-quoted by the transpiler
    /// (`format_backtick`) — the injected `@format` block must target that
    /// exact shape, not the unquoted `name <- value` a naive pattern would.
    #[test]
    fn top_level_variable_gets_format_block_on_backtick_quoted_declaration() {
        let spg = Spg {
            context: String::new(),
            package: "pkg".into(),
            version: "0.1.0".into(),
            nodes: vec![variable_node("pi", &[], "num")],
            edges: vec![],
        };
        let entries = build_roxygen_entries(&spg);
        let content = "#' @export\n`pi` <- 3.14159 |> as.Number()\n".to_string();
        let injected = inject_roxygen_headers(content, &entries);
        assert!(injected.contains("#' @format \\code{num}"), "{}", injected);
        assert!(injected.contains("`pi` <- 3.14159"), "{}", injected);
    }

    /// A module-nested exported variable is emitted twice in R: once as the
    /// real (backtick-quoted) declaration inside `local({...})`, once as an
    /// unquoted top-level re-export (`name <- Module$name`). Both must get
    /// exactly one `@format` block each — this is a regression test for a bug
    /// where an unquoted P1 pattern was a substring of the P3 re-export
    /// pattern, causing `.replace()` to double-inject into the re-export line.
    #[test]
    fn module_nested_variable_gets_exactly_one_block_per_occurrence() {
        let spg = Spg {
            context: String::new(),
            package: "pkg".into(),
            version: "0.1.0".into(),
            nodes: vec![variable_node("degrees", &["Geo"], "num")],
            edges: vec![],
        };
        let entries = build_roxygen_entries(&spg);
        let content = "local({\n#' @export\n`degrees` <- 90 |> as.Number()\nGeo$degrees <- degrees\n})\n#' @export\ndegrees <- Geo$degrees\n".to_string();
        let injected = inject_roxygen_headers(content, &entries);
        let occurrences = injected.matches("#' @format \\code{num}").count();
        assert_eq!(
            occurrences, 2,
            "expected exactly one block for the local() declaration and one for the re-export, got:\n{}",
            injected
        );
    }

    /// An un-annotated `let` never reaches the SPG at all (see the
    /// `Lang::Let` arm in `builder.rs`), so there is nothing to inject —
    /// `build_roxygen_entries` must simply produce no entry for it.
    #[test]
    fn no_entry_without_a_variable_node() {
        let spg = Spg {
            context: String::new(),
            package: "pkg".into(),
            version: "0.1.0".into(),
            nodes: vec![],
            edges: vec![],
        };
        let entries = build_roxygen_entries(&spg);
        assert!(entries.is_empty());
    }
}

#[cfg(test)]
mod r_path_tests {
    use super::r_path;
    use std::path::Path;

    /// The bug this fixes: a Windows absolute path interpolated into an
    /// R string literal makes R's parser read `\U` as a unicode escape
    /// and abort (`devtools::install_local('C:\Users\...')`). Forward
    /// slashes are valid path separators in R on Windows too.
    #[test]
    fn windows_backslashes_become_forward_slashes() {
        let p = Path::new(r"C:\Users\Desktop\TypR\mytestpkg");
        assert_eq!(r_path(p), "C:/Users/Desktop/TypR/mytestpkg");
    }

    /// Unix paths contain no backslashes — the conversion must be a
    /// no-op so Linux/macOS behavior is unchanged.
    #[test]
    fn unix_paths_are_unchanged() {
        let p = Path::new("/home/user/mytestpkg");
        assert_eq!(r_path(p), "/home/user/mytestpkg");
    }

    /// A bare "." (the fallback when the current directory can't be
    /// read) must survive untouched.
    #[test]
    fn dot_fallback_is_unchanged() {
        assert_eq!(r_path(Path::new(".")), ".");
    }

    /// The generated R command must not contain any backslash that R
    /// could misread as an escape sequence.
    #[test]
    fn generated_r_command_contains_no_backslash() {
        let p = Path::new(r"C:\Users\Desktop\TypR\mytestpkg");
        let cmd = format!("devtools::install_local('{}')", r_path(p));
        assert!(!cmd.contains('\\'), "{}", cmd);
        assert_eq!(cmd, "devtools::install_local('C:/Users/Desktop/TypR/mytestpkg')");
    }
}

#[cfg(test)]
mod run_script_error_tests {
    use super::run_script_error;
    use std::io::{Error, ErrorKind};

    #[test]
    fn missing_rscript_suggests_setup_r() {
        let error = Error::new(ErrorKind::NotFound, "program not found");
        let message = run_script_error(&error);

        assert!(message.contains("Failed to execute Rscript: program not found"));
        assert!(message.contains("Please install R with `typr setup-r`."));
    }

    #[test]
    fn other_execution_errors_keep_the_existing_message() {
        let error = Error::new(ErrorKind::PermissionDenied, "permission denied");

        assert_eq!(run_script_error(&error), "Failed to execute Rscript: permission denied");
    }
}

#[cfg(test)]
mod repl_file_tests {
    use super::{append_repl_chunk, write_header};
    use std::fs;
    use typr_core::components::context::config::Environment;
    use typr_core::components::context::Context;

    fn fresh_dir(name: &str) -> std::path::PathBuf {
        let dir = std::env::temp_dir().join(format!("typr-{}-{}", name, std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        dir
    }

    /// Two chunks appended back to back stay on separate lines.
    #[test]
    fn chunks_are_separated_by_a_newline() {
        let dir = fresh_dir("repl-chunks");
        let path = dir.join(".repl.R");
        append_repl_chunk(&path, "f(c(\"A\"))");
        append_repl_chunk(&path, "g <- function(x, ...) UseMethod('g', x)\n");
        append_repl_chunk(&path, "");
        let content = fs::read_to_string(&path).unwrap();
        assert_eq!(content, "f(c(\"A\"))\ng <- function(x, ...) UseMethod('g', x)\n");
        let _ = fs::remove_dir_all(&dir);
    }

    /// The bug: `types.R`'s content ends with `.typr_register_tags(c(...))`
    /// and no newline, so the generic stubs written next were glued to it.
    #[test]
    fn repl_header_ends_every_chunk_with_a_newline() {
        let dir = fresh_dir("repl-header");
        write_header(Context::default(), &dir, Environment::Repl, "");
        let content = fs::read_to_string(dir.join(".repl.R")).unwrap();
        assert!(content.ends_with('\n'), "{content}");
        for line in content.lines().filter(|l| l.contains(".typr_register_tags(")) {
            assert!(
                line.trim_end().ends_with("))"),
                "tag registration runs into the next chunk: {line}"
            );
        }
        let _ = fs::remove_dir_all(&dir);
    }
}
