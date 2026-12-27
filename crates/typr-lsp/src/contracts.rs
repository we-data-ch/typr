//! Contract files (`spec/**/*.spec.ty`) in the editor: the LSP side of
//! `typr_core::processes::conformance` (rfcs/0037-project-ledger.md), mirroring what
//! `typr check` does for one file.
//!
//! - A file of `TypR/` sees the contract's types; `TypR/main.ty`, the whole program, also gets
//!   the contract's tests and promises (`T064`–`T066`).
//! - A contract file is checked on its own (the other contract files' types and promises,
//!   then the buffer), then against `TypR/main.ty` read from disk: its `T063`, and the `T065`
//!   / `T066` of its own promises, shown on the promise.
//!
//! The other contract files and `TypR/` are read from disk: an unsaved edit in another buffer
//! is seen once it is saved.

use std::path::{Path, PathBuf};

use nom_locate::LocatedSpan;
use typr_core::components::context::config::Environment;
use typr_core::components::context::Context;
use typr_core::components::error_message::typr_error::TypRError;
use typr_core::components::language::Lang;
use typr_core::processes::conformance::{self, Contract, FileRole};
use typr_core::processes::parsing::parse;

/// What the type checker sees for one file, and what conformance reports about it.
pub struct Prepared {
    /// The program to type-check in place of the file alone.
    pub program: Lang,
    /// Errors known before type checking (`T063`, `T064`).
    pub errors: Vec<TypRError>,
    /// For a contract file: the second pass against `TypR/` (contract, program).
    conformance: Option<(Contract, Lang)>,
    /// For `TypR/main.ty`: the contract and the program before weaving, for `verify`.
    entry: Option<(Contract, Lang)>,
}

impl Prepared {
    fn unchanged(program: Lang) -> Prepared {
        Prepared {
            program,
            errors: Vec::new(),
            conformance: None,
            entry: None,
        }
    }

    /// Errors found once `program` has been type-checked into `context`. For a contract file
    /// this type-checks `TypR/` with the contract woven in; the errors located elsewhere are
    /// dropped later by the caller's file filter.
    pub fn after_typing(&self, context: &Context, base: &Context) -> Vec<TypRError> {
        let mut out = Vec::new();
        if let Some((contract, program)) = &self.entry {
            out.extend(conformance::verify(contract, program, context));
        }
        if let Some((contract, program)) = &self.conformance {
            let woven = conformance::weave_pending(contract, program.clone());
            if let Ok(checked) = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                typr_core::typing_with_errors(base, &woven)
            })) {
                out.extend(checked.get_errors().iter().cloned());
                out.extend(conformance::verify(contract, program, checked.get_context()));
            }
        }
        out
    }
}

/// The role of the file at `path` and its project root, or `None` outside a project.
fn role_of(path: &str) -> Option<(FileRole, PathBuf, PathBuf)> {
    let root = crate::metaprogramming::find_project_root(path)?;
    let file = std::path::absolute(path).unwrap_or_else(|_| PathBuf::from(path));
    let role = match file.strip_prefix(&root) {
        Ok(relative) => conformance::file_role(&relative.to_string_lossy()),
        Err(_) => FileRole::Other,
    };
    Some((role, root, file))
}

/// Whether the file at `path` is a contract file of a project. Its `mod` imports must not be
/// expanded: they would be read from `TypR/` (they are `T067` instead).
pub fn is_contract(path: &str) -> bool {
    matches!(role_of(path), Some((FileRole::Contract, ..)))
}

/// The program to check for the buffer `ast` of the file at `path`: expanded, unless it is a
/// contract file (see [`is_contract`]).
pub fn prepare(path: &str, ast: Lang, environment: Environment) -> Prepared {
    if environment != Environment::Project {
        return Prepared::unchanged(ast);
    }
    let Some((role, root, file)) = role_of(path) else {
        return Prepared::unchanged(ast);
    };
    match role {
        FileRole::Other => Prepared::unchanged(ast),
        FileRole::Program => {
            let contract = load(&root, None);
            if contract.is_empty() {
                return Prepared::unchanged(ast);
            }
            let is_entry = file == root.join("TypR").join("main.ty");
            let contract = if is_entry { contract } else { contract.types_only() };
            let errors = conformance::redeclared(&contract, &ast);
            Prepared {
                program: conformance::weave(&contract, ast.clone()),
                errors,
                conformance: None,
                entry: is_entry.then_some((contract, ast)),
            }
        }
        FileRole::Contract => {
            let others = load(&root, Some(&file));
            let (own, mut errors) = conformance::split(&ast);
            let program = conformance::standalone(&others, ast);
            let conformance = typr_program(&root, environment).map(|typr| {
                let mut contract = others;
                contract.extend(own);
                errors.extend(conformance::redeclared(&contract, &typr));
                (contract, typr)
            });
            Prepared {
                program,
                errors,
                conformance,
                entry: None,
            }
        }
    }
}

/// `TypR/main.ty`, read from disk and expanded, or `None` when it is missing or does not parse.
fn typr_program(root: &Path, environment: Environment) -> Option<Lang> {
    let main = root.join("TypR").join("main.ty");
    let ast = parse_file(&main)?;
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        crate::metaprogramming::metaprogrammation(ast, environment)
    }))
    .ok()
}

fn parse_file(path: &Path) -> Option<Lang> {
    let content = std::fs::read_to_string(path).ok()?;
    let name = path.to_string_lossy().into_owned();
    let span = LocatedSpan::new_extra(content.as_str(), name);
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| parse(span))).ok()?;
    result.errors.is_empty().then_some(result.ast)
}

/// Every contract file of the project at `root` except `except`, read from disk. A file that
/// does not parse is left out: it gets its own diagnostics when it is opened.
fn load(root: &Path, except: Option<&Path>) -> Contract {
    let mut files = Vec::new();
    walk(root, &root.join("spec"), &mut files);
    files.sort();
    let mut contract = Contract::default();
    for (relative, path) in files {
        if conformance::file_role(&relative) != FileRole::Contract || Some(path.as_path()) == except {
            continue;
        }
        if let Some(ast) = parse_file(&path) {
            contract.extend(conformance::split(&ast).0);
        }
    }
    contract
}

fn walk(root: &Path, dir: &Path, out: &mut Vec<(String, PathBuf)>) {
    let Ok(entries) = std::fs::read_dir(dir) else { return };
    for entry in entries.filter_map(|e| e.ok()) {
        let path = entry.path();
        if path.is_dir() {
            walk(root, &path, out);
        } else if let Ok(relative) = path.strip_prefix(root) {
            out.push((relative.to_string_lossy().replace('\\', "/"), path));
        }
    }
}
