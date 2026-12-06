//! Contract files (`spec/*.spec.ty`) in a project build: the file-system side of
//! `typr_core::processes::conformance` (rfcs/0037-project-ledger.md).

use std::path::{Path, PathBuf};

use typr_core::components::context::config::Environment;
use typr_core::components::context::Context;
use typr_core::components::error_message::syntax_error::SyntaxError;
use typr_core::components::error_message::typr_error::TypRError;
use typr_core::components::language::Lang;
use typr_core::processes::conformance::{self, Contract, FileRole};

#[derive(Default)]
pub struct Loaded {
    pub contract: Contract,
    /// `(path, content hash)` of every contract file: a change invalidates the build cache.
    pub files: Vec<(String, u64)>,
    /// `T063`, known before type checking.
    pub errors: Vec<TypRError>,
    pub syntax_errors: Vec<SyntaxError>,
    /// Contract files left out because they do not parse (relative paths).
    pub unparsable: Vec<String>,
}

impl Loaded {
    pub fn is_empty(&self) -> bool {
        self.contract.is_empty() && self.errors.is_empty() && self.syntax_errors.is_empty()
    }
}

/// Every `spec/**/*.spec.ty` of the project, parsed and taken apart.
pub fn load(root: &Path, environment: Environment) -> Loaded {
    load_except(root, environment, None)
}

/// Like [`load`], leaving out the contract file `except` (the one being checked on its own).
pub fn load_except(root: &Path, _environment: Environment, except: Option<&Path>) -> Loaded {
    let except = except.map(|p| std::path::absolute(p).unwrap_or_else(|_| p.to_path_buf()));
    let mut loaded = Loaded {
        contract: Contract::default(),
        files: Vec::new(),
        errors: Vec::new(),
        syntax_errors: Vec::new(),
        unparsable: Vec::new(),
    };
    for relative in crate::ledger::files_under(root, "spec") {
        if conformance::file_role(&relative) != FileRole::Contract {
            continue;
        }
        let path: PathBuf = root.join(&relative);
        if except.is_some() && std::path::absolute(&path).ok() == except {
            continue;
        }
        let Ok(content) = std::fs::read_to_string(&path) else {
            continue;
        };
        // Not expanded: a contract file's `mod` would be resolved in `TypR/` (`T067` instead).
        let (lang, syntax_errors) = crate::engine::parse_code_unexpanded(&path);
        loaded
            .files
            .push((path.to_string_lossy().into_owned(), crate::cache::hash_str(&content)));
        if !syntax_errors.is_empty() {
            // Left out of the contract: what it declares is unreliable, and the error says so.
            loaded.syntax_errors.extend(syntax_errors);
            loaded.unparsable.push(relative);
            continue;
        }
        let (part, errors) = conformance::split(&lang);
        loaded.contract.extend(part);
        loaded.errors.extend(errors);
    }
    loaded
}

/// The role of `path` in the project at `root` (`Other` when it is not under `root`).
pub fn role_in(root: &Path, path: &Path) -> FileRole {
    let absolute = |p: &Path| std::path::absolute(p).unwrap_or_else(|_| p.to_path_buf());
    match absolute(path).strip_prefix(absolute(root)) {
        Ok(relative) => conformance::file_role(&relative.to_string_lossy()),
        Err(_) => FileRole::Other,
    }
}

/// The program to type-check: contract types, `TypR/`, contract tests.
pub fn weave(loaded: &Loaded, program: Lang) -> Lang {
    conformance::weave(&loaded.contract, program)
}

/// Everything conformance reports, once `program` (`TypR/` alone) has been type-checked.
pub fn errors(loaded: &Loaded, program: &Lang, context: &Context) -> Vec<TypRError> {
    let mut all = loaded.errors.clone();
    all.extend(conformance::redeclared(&loaded.contract, program));
    all.extend(conformance::verify(&loaded.contract, program, context));
    all
}

pub fn show(errors: &[TypRError]) {
    for error in errors {
        eprintln!("{}", error.clone().display());
    }
}
