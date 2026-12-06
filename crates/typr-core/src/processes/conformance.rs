//! Contract files and conformance (rfcs/0037-project-ledger.md).
//!
//! A contract file (`spec/*.spec.ty`) declares: types, `@name: T;` signatures and `Test {}`
//! blocks. For a project, the contract is loaded before `TypR/`:
//!
//! 1. [`split`] separates what the contract *promises* (its signatures) from what is put in
//!    scope (its types), and reports a definition as `T063`;
//! 2. [`weave`] builds the program the type checker sees: contract types, then `TypR/`, then
//!    the contract's tests (which call what `TypR/` defines);
//! 3. [`redeclared`] reports a contract type declared again in `TypR/` (`T064`);
//! 4. [`verify`] compares each promised signature with the definition, exactly: a missing one
//!    is `T065`, a different one `T066`. "Exactly", because function subtyping is weak
//!    (decision 0033), so a looser relation would accept or reject for the wrong reasons.
//!
//! Pure logic on `Lang`: no file access, so the CLI, the LSP and the WASM build share it.

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::Lang;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::Type;

/// What a contract file promises: `@name: T;`.
#[derive(Debug, Clone)]
pub struct Promise {
    pub name: String,
    pub signature: Type,
    pub help_data: HelpData,
    /// The `@name: T;` statement itself, for [`standalone`].
    pub statement: Lang,
}

/// A contract file, taken apart.
#[derive(Debug, Clone, Default)]
pub struct Contract {
    /// Types (and anything else that is not a signature or a test): in scope in `TypR/`.
    pub declarations: Vec<Lang>,
    /// `Test {}` blocks: part of the test build.
    pub tests: Vec<Lang>,
    pub promises: Vec<Promise>,
}

impl Contract {
    pub fn is_empty(&self) -> bool {
        self.declarations.is_empty() && self.tests.is_empty() && self.promises.is_empty()
    }

    /// Absorb another contract file.
    pub fn extend(&mut self, other: Contract) {
        self.declarations.extend(other.declarations);
        self.tests.extend(other.tests);
        self.promises.extend(other.promises);
    }

    /// The types alone, what a file of `TypR/` sees when it is checked on its own: its tests
    /// call what the whole program defines, and its promises are checked against the whole
    /// program, so neither belongs to one file.
    pub fn types_only(&self) -> Contract {
        Contract {
            declarations: self.declarations.clone(),
            tests: Vec::new(),
            promises: Vec::new(),
        }
    }
}

/// Where a file sits in a project, as conformance sees it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FileRole {
    /// `spec/**/*.spec.ty`, witnesses excluded: a contract file.
    Contract,
    /// `TypR/**`: the code the contract is checked against.
    Program,
    /// Anything else (a witness, a script outside the project's folders).
    Other,
}

/// The role of the file at `relative`, a path from the project root (`/` or `\` separators).
pub fn file_role(relative: &str) -> FileRole {
    let path = relative.replace('\\', "/");
    let path = path.trim_start_matches("./");
    if path.starts_with("spec/") && !path.starts_with("spec/witnesses/") && path.ends_with(".spec.ty") {
        FileRole::Contract
    } else if path.starts_with("TypR/") {
        FileRole::Program
    } else {
        FileRole::Other
    }
}

/// A contract file checked on its own: the types and promises of the other contract files
/// (`others`), then the file itself, signatures included. Until `TypR/` defines them, the
/// signatures stand for the promised functions, so the file's tests type-check against what
/// the contract promises, and a contract can be checked before any code exists (gate 1).
/// Only the *types* of the other files are taken: anything else they hold is theirs to answer
/// for, when they are checked.
pub fn standalone(others: &Contract, file: Lang) -> Lang {
    let help_data = file.get_help_data();
    let body: Vec<Lang> = match file {
        Lang::Lines { value, .. } => value,
        other => vec![other],
    };
    // Every type first, this file's included and in dependency order: a type of another file
    // may name one this file declares. An import is `T067` (see [`split`]); left in, it would
    // also be reported as undefined.
    let is_type = |d: &Lang| matches!(d, Lang::Alias { .. });
    let types: Vec<Lang> = others
        .declarations
        .iter()
        .chain(body.iter())
        .filter(|d| is_type(d))
        .cloned()
        .collect();
    let mut value = in_dependency_order(&types);
    value.extend(others.promises.iter().map(|p| p.statement.clone()));
    value.extend(body.into_iter().filter(|s| !is_type(s) && !is_import(s)));
    Lang::Lines { value, help_data }
}

fn statements(lang: &Lang) -> Vec<&Lang> {
    match lang {
        Lang::Lines { value, .. } => value.iter().collect(),
        other => vec![other],
    }
}

fn is_function(lang: &Lang) -> bool {
    matches!(lang, Lang::Function { .. } | Lang::Lambda { .. })
}

fn name_of(lang: &Lang) -> String {
    match lang {
        Lang::Variable { name, .. } => name.clone(),
        other => other.simple_print(),
    }
}

/// How an import reads in a message: `mod x` or `use x` (the module, without its selector).
fn import_text(lang: &Lang) -> String {
    match lang {
        Lang::ModuleImport { value, .. } => format!("mod {}", value),
        Lang::UseModule { module_path, .. } => format!("use {}", module_path.join("::")),
        other => other.simple_print(),
    }
}

fn is_import(lang: &Lang) -> bool {
    matches!(lang, Lang::ModuleImport { .. } | Lang::UseModule { .. })
}

/// Take one parsed contract file apart. A function with a body is `T063`.
pub fn split(lang: &Lang) -> (Contract, Vec<TypRError>) {
    let mut contract = Contract::default();
    let mut errors = Vec::new();
    for statement in statements(lang) {
        match statement {
            Lang::Signature {
                identifier,
                target_type,
                help_data,
                ..
            } => contract.promises.push(Promise {
                name: identifier.get_name(),
                signature: target_type.clone(),
                help_data: help_data.clone(),
                statement: statement.clone(),
            }),
            Lang::TestBlock { .. } => contract.tests.push(statement.clone()),
            Lang::ModuleImport { .. } | Lang::UseModule { .. } => {
                errors.push(TypRError::type_error(TypeError::ContractImport(
                    import_text(statement),
                    statement.get_help_data(),
                )))
            }
            Lang::Let {
                variable,
                expression,
                help_data,
                ..
            } if is_function(expression) => errors.push(TypRError::type_error(TypeError::ContractBody(
                name_of(variable),
                help_data.clone(),
            ))),
            other => contract.declarations.push(other.clone()),
        }
    }
    (contract, errors)
}

/// Contract declarations in an order the type checker accepts: a type comes after the types
/// it names. Contract files are read in path order (`circle.spec.ty` before `coords.spec.ty`),
/// which says nothing about which type uses which. Stable: otherwise the original order is
/// kept, and a cycle is left as it is (the type checker reports it).
fn in_dependency_order(declarations: &[Lang]) -> Vec<Lang> {
    let alias_name = |d: &Lang| match d {
        Lang::Alias { identifier, .. } => Some(name_of(identifier)),
        _ => None,
    };
    let names: Vec<Option<String>> = declarations.iter().map(alias_name).collect();
    // The other declared types each declaration names.
    let deps: Vec<Vec<usize>> = declarations
        .iter()
        .enumerate()
        .map(|(i, d)| {
            let Lang::Alias { target_type, .. } = d else { return Vec::new() };
            let words: Vec<String> = target_type
                .pretty()
                .split(|c: char| !(c.is_alphanumeric() || c == '_'))
                .filter(|w| !w.is_empty())
                .map(str::to_string)
                .collect();
            names
                .iter()
                .enumerate()
                .filter(|(j, n)| *j != i && n.as_ref().is_some_and(|n| words.contains(n)))
                .map(|(j, _)| j)
                .collect()
        })
        .collect();
    let mut placed = vec![false; declarations.len()];
    let mut out = Vec::with_capacity(declarations.len());
    while out.len() < declarations.len() {
        let next = (0..declarations.len())
            .find(|&i| !placed[i] && deps[i].iter().all(|&j| placed[j]))
            .or_else(|| (0..declarations.len()).find(|&i| !placed[i]))
            .expect("an unplaced declaration remains");
        placed[next] = true;
        out.push(declarations[next].clone());
    }
    out
}

/// The program the type checker sees: contract types, `TypR/`, contract tests.
pub fn weave(contract: &Contract, program: Lang) -> Lang {
    if contract.is_empty() {
        return program;
    }
    let help_data = program.get_help_data();
    let mut value: Vec<Lang> = in_dependency_order(&contract.declarations);
    match program {
        Lang::Lines { value: body, .. } => value.extend(body),
        other => value.push(other),
    }
    value.extend(contract.tests.clone());
    Lang::Lines { value, help_data }
}

/// The names of the types a statement list declares at its top level.
fn declared_types(statements: &[&Lang]) -> Vec<(String, HelpData)> {
    statements
        .iter()
        .filter_map(|s| match s {
            Lang::Alias {
                identifier, help_data, ..
            } => Some((name_of(identifier), help_data.clone())),
            _ => None,
        })
        .collect()
}

/// The names `program` defines at its top level.
fn defined_names(program: &Lang) -> Vec<String> {
    statements(program)
        .iter()
        .filter_map(|s| match s {
            Lang::Let { variable, .. } => Some(name_of(variable)),
            _ => None,
        })
        .collect()
}

/// [`weave`], with the promises `program` does not define yet put in scope as signatures: the
/// view of a contract file, where a missing definition is reported once, as `T065`, and the
/// contract's tests are still checked against what it promises.
pub fn weave_pending(contract: &Contract, program: Lang) -> Lang {
    let defined = defined_names(&program);
    let mut with_pending = contract.clone();
    with_pending.declarations.extend(
        contract
            .promises
            .iter()
            .filter(|p| !defined.contains(&p.name))
            .map(|p| p.statement.clone()),
    );
    weave(&with_pending, program)
}

/// `T064`: a type declared by the contract, declared again in `TypR/`.
pub fn redeclared(contract: &Contract, program: &Lang) -> Vec<TypRError> {
    let promised: Vec<String> = declared_types(&contract.declarations.iter().collect::<Vec<_>>())
        .into_iter()
        .map(|(name, _)| name)
        .collect();
    declared_types(&statements(program))
        .into_iter()
        .filter(|(name, _)| promised.contains(name))
        .map(|(name, help_data)| TypRError::type_error(TypeError::ContractRedeclared(name, help_data)))
        .collect()
}

/// `T065` / `T066`: every promise must be defined in `TypR/`, with exactly its signature.
/// `program` is `TypR/` alone (before [`weave`]); `context` is the one after type checking.
pub fn verify(contract: &Contract, program: &Lang, context: &Context) -> Vec<TypRError> {
    let defined = defined_names(program);
    let mut errors = Vec::new();
    for promise in &contract.promises {
        if !defined.contains(&promise.name) {
            errors.push(TypRError::type_error(TypeError::ContractMissing(
                promise.name.clone(),
                promise.signature.clone(),
                promise.help_data.clone(),
            )));
            continue;
        }
        let found: Vec<Type> = context
            .typing_context
            .entries_named(&promise.name)
            .into_iter()
            .map(|(_, typ)| typ)
            .collect();
        if !found.contains(&promise.signature) {
            if let Some(first) = found.into_iter().next() {
                errors.push(TypRError::type_error(TypeError::ContractMismatch(
                    promise.name.clone(),
                    promise.signature.clone(),
                    first,
                    promise.help_data.clone(),
                )));
            }
        }
    }
    errors
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::processes::parsing::parse_from_string;
    use crate::processes::type_checking::typing_with_errors;

    /// Run the whole pipeline on a contract and a program; return the sorted codes.
    fn codes(contract_src: &str, program_src: &str) -> Vec<&'static str> {
        let (contract, mut errors) = split(&parse_from_string(contract_src, "spec/a.spec.ty"));
        let program = parse_from_string(program_src, "TypR/main.ty");
        errors.extend(redeclared(&contract, &program));
        let checked = typing_with_errors(&Context::default(), &weave(&contract, program.clone()));
        errors.extend(checked.get_errors().iter().cloned());
        errors.extend(verify(&contract, &program, checked.get_context()));
        let mut out: Vec<&'static str> = errors
            .iter()
            .map(|e| match e {
                TypRError::Type(t) => t.code(),
                _ => "other",
            })
            .collect();
        out.sort();
        out
    }

    const CONTRACT: &str = "type Meters <- int;\n@distance: (Meters, Meters) -> int;\n";

    #[test]
    fn a_definition_with_the_promised_signature_conforms() {
        let program = "let distance <- fn(a: Meters, b: Meters): int { a + b };";
        assert_eq!(codes(CONTRACT, program), Vec::<&str>::new());
    }

    #[test]
    fn contract_types_are_in_scope_in_the_program() {
        let program = "let keep <- fn(a: Meters): Meters { a };";
        assert_eq!(codes("type Meters <- int;\n", program), Vec::<&str>::new());
    }

    #[test]
    fn a_missing_definition_is_t065() {
        assert_eq!(codes(CONTRACT, "let other <- fn(a: int): int { a };"), vec!["T065"]);
    }

    #[test]
    fn a_different_signature_is_t066() {
        let program = "let distance <- fn(a: Meters): int { a };";
        assert_eq!(codes(CONTRACT, program), vec!["T066"]);
    }

    #[test]
    fn a_return_type_that_differs_is_t066() {
        let program = "let distance <- fn(a: Meters, b: Meters): num { 1.5 };";
        assert_eq!(codes(CONTRACT, program), vec!["T066"]);
    }

    #[test]
    fn a_definition_in_a_contract_is_t063() {
        let contract = "let helper <- fn(a: int): int { a };\n";
        assert_eq!(codes(contract, ""), vec!["T063"]);
    }

    #[test]
    fn redeclaring_a_contract_type_is_t064() {
        let program = "type Meters <- int;\nlet distance <- fn(a: Meters, b: Meters): int { a };";
        assert!(codes(CONTRACT, program).contains(&"T064"));
    }

    #[test]
    fn file_roles_follow_the_ledger_layout() {
        assert_eq!(file_role("spec/dist.spec.ty"), FileRole::Contract);
        assert_eq!(file_role("./spec/sub/a.spec.ty"), FileRole::Contract);
        assert_eq!(file_role("spec\\a.spec.ty"), FileRole::Contract);
        assert_eq!(file_role("spec/witnesses/0001/a.spec.ty"), FileRole::Other);
        assert_eq!(file_role("spec/notes.ty"), FileRole::Other);
        assert_eq!(file_role("TypR/main.ty"), FileRole::Program);
        assert_eq!(file_role("TypR/geo.ty"), FileRole::Program);
        assert_eq!(file_role("script.ty"), FileRole::Other);
    }

    #[test]
    fn a_module_file_sees_the_contract_types() {
        let (contract, _) = split(&parse_from_string(CONTRACT, "spec/a.spec.ty"));
        let program = parse_from_string("let keep <- fn(a: Meters): Meters { a };", "TypR/geo.ty");
        let checked = typing_with_errors(&Context::default(), &weave(&contract.types_only(), program));
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
    }

    #[test]
    fn a_contract_checked_alone_sees_its_own_promises() {
        let others = split(&parse_from_string(
            "type Meters <- int;\n@origin: () -> Meters;\n",
            "spec/a.spec.ty",
        ))
        .0;
        let file = parse_from_string(
            "@distance: (Meters, Meters) -> Meters;\nlet d <- distance(origin(), 2);\n",
            "spec/b.spec.ty",
        );
        let checked = typing_with_errors(&Context::default(), &standalone(&others, file));
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
    }

    #[test]
    fn an_import_in_a_contract_is_t067_and_nothing_else() {
        let contract = "mod coords;\nuse coords::Coords;\ntype Meters <- int;\n";
        assert_eq!(codes(contract, ""), vec!["T067", "T067"]);
        let (parsed, _) = split(&parse_from_string(contract, "spec/a.spec.ty"));
        let checked = typing_with_errors(
            &Context::default(),
            &standalone(&Contract::default(), parse_from_string(contract, "spec/a.spec.ty")),
        );
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
        assert_eq!(parsed.declarations.len(), 1);
    }

    #[test]
    fn a_contract_checked_alone_takes_only_the_types_of_the_others() {
        let others = split(&parse_from_string(
            "type Meters <- int;\nlet broken <- undefined_thing(1);\n",
            "spec/a.spec.ty",
        ))
        .0;
        let file = parse_from_string("type Km <- Meters;\n", "spec/b.spec.ty");
        let checked = typing_with_errors(&Context::default(), &standalone(&others, file));
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
    }

    #[test]
    fn contract_types_are_ordered_by_dependency_not_by_file() {
        // `circle.spec.ty` comes before `coords.spec.ty`, and uses its type.
        let mut contract = split(&parse_from_string(
            "type Circle <- list { position: Coords };\n",
            "spec/circle.spec.ty",
        ))
        .0;
        contract.extend(split(&parse_from_string("type Coords <- [2, int];\n", "spec/coords.spec.ty")).0);
        let program = parse_from_string("let c <- fn(p: Circle): Circle { p };", "TypR/main.ty");
        let checked = typing_with_errors(&Context::default(), &weave(&contract, program));
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
        let alone = standalone(&contract, parse_from_string("type Pair <- [2, Circle];\n", "spec/pair.spec.ty"));
        let checked = typing_with_errors(&Context::default(), &alone);
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
        // Checking `coords.spec.ty` alone: the other file's `Circle` needs this file's `Coords`.
        let circle = split(&parse_from_string(
            "type Circle <- list { position: Coords };\n",
            "spec/circle.spec.ty",
        ))
        .0;
        let alone = standalone(&circle, parse_from_string("type Coords <- [2, int];\n", "spec/coords.spec.ty"));
        let checked = typing_with_errors(&Context::default(), &alone);
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
    }

    #[test]
    fn the_codes_are_in_the_registry() {
        for code in ["T063", "T064", "T065", "T066", "T067"] {
            assert!(crate::components::error_message::typr_error::is_known_code(code));
        }
    }
}
