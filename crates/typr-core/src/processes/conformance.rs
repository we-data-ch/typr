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
use crate::components::r#type::Type;

/// What a contract file promises: `@name: T;`.
#[derive(Debug, Clone)]
pub struct Promise {
    pub name: String,
    pub signature: Type,
    pub help_data: HelpData,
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
            }),
            Lang::TestBlock { .. } => contract.tests.push(statement.clone()),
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

/// The program the type checker sees: contract types, `TypR/`, contract tests.
pub fn weave(contract: &Contract, program: Lang) -> Lang {
    if contract.is_empty() {
        return program;
    }
    let help_data = program.get_help_data();
    let mut value: Vec<Lang> = contract.declarations.clone();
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
    let defined: Vec<String> = statements(program)
        .iter()
        .filter_map(|s| match s {
            Lang::Let { variable, .. } => Some(name_of(variable)),
            _ => None,
        })
        .collect();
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
        if !found.iter().any(|typ| *typ == promise.signature) {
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
        errors.extend(verify(&contract, &program, &checked.get_context()));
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
    fn the_codes_are_in_the_registry() {
        for code in ["T063", "T064", "T065", "T066"] {
            assert!(crate::components::error_message::typr_error::is_known_code(code));
        }
    }
}
