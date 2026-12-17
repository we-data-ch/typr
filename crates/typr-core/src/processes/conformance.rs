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
//! A contract file may also describe a module of `TypR/` with a `module m { … }` block
//! (rfcs/0000-module-contracts.md): its types live in the contract module
//! `spec::m` ([`CONTRACT_ROOT`]), which code imports explicitly (`use spec::m::T;`), and each
//! `@f: T;` in it promises that module `m` defines a public `f` of type `T` (`T065`, `T066`,
//! `T068`).
//!
//! Pure logic on `Lang`: no file access, so the CLI, the LSP and the WASM build share it.

use crate::components::context::config::{Config, Environment};
use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::use_lang::UseSelector;
use crate::components::language::var::Var;
use crate::components::language::{Lang, ModulePosition};
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::Type;
use crate::processes::type_checking::type_comparison::reduce_type;

/// The module that holds the types of the contract's module blocks: `use spec::coords::Coords;`.
/// The name is reserved in a project with module blocks.
pub const CONTRACT_ROOT: &str = "spec";

/// What a contract file promises: `@name: T;`.
#[derive(Debug, Clone)]
pub struct Promise {
    pub name: String,
    pub signature: Type,
    pub help_data: HelpData,
    /// The `@name: T;` statement itself, for [`standalone`].
    pub statement: Lang,
}

/// A `module m { … }` block of a contract file: what module `m` of `TypR/` must provide.
#[derive(Debug, Clone)]
pub struct ModuleContract {
    pub name: String,
    /// Its type declarations, public: they become the members of `spec::m`.
    pub types: Vec<Lang>,
    /// The `use spec::…;` the block's file (or the block) writes, as written.
    pub uses: Vec<Lang>,
    /// Its `@f: T;`: module `m` defines a public `f` of type exactly `T`.
    pub promises: Vec<Promise>,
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
    /// `module m { … }` blocks, one per module (blocks for the same module are merged).
    pub modules: Vec<ModuleContract>,
    /// Top-level `use spec::…;`, for the tests and top-level signatures.
    pub uses: Vec<Lang>,
}

impl Contract {
    pub fn is_empty(&self) -> bool {
        self.declarations.is_empty()
            && self.tests.is_empty()
            && self.promises.is_empty()
            && self.modules.is_empty()
            && self.uses.is_empty()
    }

    /// Absorb another contract file.
    pub fn extend(&mut self, other: Contract) {
        self.declarations.extend(other.declarations);
        self.tests.extend(other.tests);
        self.promises.extend(other.promises);
        for module in other.modules {
            match self.modules.iter_mut().find(|m| m.name == module.name) {
                Some(existing) => {
                    existing.types.extend(module.types);
                    for u in module.uses {
                        if !existing.uses.iter().any(|e| use_key(e) == use_key(&u)) {
                            existing.uses.push(u);
                        }
                    }
                    existing.promises.extend(module.promises);
                }
                None => self.modules.push(module),
            }
        }
        for u in other.uses {
            if !self.uses.iter().any(|e| use_key(e) == use_key(&u)) {
                self.uses.push(u);
            }
        }
    }

    /// The types alone, what a file of `TypR/` sees when it is checked on its own: its tests
    /// call what the whole program defines, and its promises are checked against the whole
    /// program, so neither belongs to one file.
    pub fn types_only(&self) -> Contract {
        Contract {
            declarations: self.declarations.clone(),
            tests: Vec::new(),
            promises: Vec::new(),
            modules: self
                .modules
                .iter()
                .map(|m| ModuleContract {
                    promises: Vec::new(),
                    ..m.clone()
                })
                .collect(),
            uses: Vec::new(),
        }
    }
}

/// What a `use` imports, to compare two of them: the path and the selector.
fn use_key(lang: &Lang) -> String {
    match lang {
        Lang::UseModule {
            module_path, selector, ..
        } => format!("{}::{:?}", module_path.join("::"), selector),
        other => other.simple_print(),
    }
}

/// `use spec::m…;`: an import of the contract module, allowed in a contract file.
fn is_contract_use(lang: &Lang) -> bool {
    matches!(lang, Lang::UseModule { module_path, .. }
        if module_path.len() >= 2 && module_path[0] == CONTRACT_ROOT)
}

/// `use spec::m::x;` as written inside the contract module itself: `use m::x;`.
fn sibling_use(lang: &Lang) -> Lang {
    match lang {
        Lang::UseModule {
            module_path,
            selector,
            help_data,
        } => Lang::UseModule {
            module_path: module_path[1..].to_vec(),
            selector: selector.clone(),
            help_data: help_data.clone(),
        },
        other => other.clone(),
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
    let (own, _) = split(&file);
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
    // The module blocks: their types in `spec::m`, then a stand-in module `m` whose promises
    // are public signatures, so `m::f(…)` type-checks before `TypR/` defines it.
    let mut all = others.clone();
    all.extend(own);
    if let Some(root) = contract_root(&all.modules) {
        value.push(root);
        value.extend(all.modules.iter().map(stand_in));
    }
    value.extend(all.uses.iter().cloned());
    value.extend(others.promises.iter().map(|p| p.statement.clone()));
    value.extend(
        body.into_iter()
            .filter(|s| !is_type(s) && !is_import(s) && !matches!(s, Lang::Module { .. })),
    );
    Lang::Lines { value, help_data }
}

/// The contract module: `module spec { module m { use …; types }; … }`, the modules in
/// dependency order. `None` without module blocks.
fn contract_root(modules: &[ModuleContract]) -> Option<Lang> {
    if modules.is_empty() {
        return None;
    }
    let names: Vec<&str> = modules.iter().map(|m| m.name.as_str()).collect();
    let deps: Vec<Vec<usize>> = modules
        .iter()
        .map(|m| {
            m.uses
                .iter()
                .filter_map(|u| match u {
                    Lang::UseModule { module_path, .. } => module_path.get(1),
                    _ => None,
                })
                .filter_map(|target| names.iter().position(|n| n == target))
                .collect()
        })
        .collect();
    let help_data = modules[0].help_data.clone();
    let body: Vec<Lang> = topological(modules.len(), &deps)
        .into_iter()
        .map(|i| {
            let m = &modules[i];
            let mut members: Vec<Lang> = m
                .uses
                .iter()
                .filter(|u| !matches!(u, Lang::UseModule { module_path, .. } if module_path.get(1) == Some(&m.name)))
                .map(sibling_use)
                .collect();
            members.extend(in_dependency_order(&m.types));
            Lang::Module {
                name: m.name.clone(),
                body: members,
                module_position: ModulePosition::Internal,
                config: Config::default().set_environment(Environment::Project),
                help_data: m.help_data.clone(),
            }
        })
        .collect();
    Some(Lang::Module {
        name: CONTRACT_ROOT.to_string(),
        body,
        module_position: ModulePosition::Contract,
        config: Config::default().set_environment(Environment::Project),
        help_data,
    })
}

/// The stand-in of module `m` while `TypR/` does not define it: its types and its promises
/// as public signatures. Only for checking a contract alone; never emitted.
fn stand_in(m: &ModuleContract) -> Lang {
    let mut body: Vec<Lang> = m.uses.clone();
    body.push(Lang::UseModule {
        module_path: vec![CONTRACT_ROOT.to_string(), m.name.clone()],
        selector: UseSelector::Wildcard,
        help_data: m.help_data.clone(),
    });
    body.extend(m.promises.iter().map(|p| p.statement.clone()));
    Lang::Module {
        name: m.name.clone(),
        body,
        module_position: ModulePosition::Contract,
        config: Config::default().set_environment(Environment::Project),
        help_data: m.help_data.clone(),
    }
}

/// Indices `0..n` with each one after its dependencies; stable, and a cycle is left as it is.
fn topological(n: usize, deps: &[Vec<usize>]) -> Vec<usize> {
    let mut placed = vec![false; n];
    let mut out = Vec::with_capacity(n);
    while out.len() < n {
        let next = (0..n)
            .find(|&i| !placed[i] && deps[i].iter().all(|&j| j == i || placed[j]))
            .or_else(|| (0..n).find(|&i| !placed[i]))
            .expect("an unplaced index remains");
        placed[next] = true;
        out.push(next);
    }
    out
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

/// Take one parsed contract file apart. A function with a body is `T063`, an import of a
/// module of `TypR/` is `T067`.
pub fn split(lang: &Lang) -> (Contract, Vec<TypRError>) {
    let mut contract = Contract::default();
    let mut errors = Vec::new();
    // The file's `use spec::…;` apply to its module blocks as well.
    let file_uses: Vec<Lang> = statements(lang)
        .into_iter()
        .filter(|s| is_contract_use(s))
        .cloned()
        .collect();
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
            s if is_contract_use(s) => contract.uses.push(s.clone()),
            Lang::ModuleImport { .. } | Lang::UseModule { .. } => errors.push(TypRError::type_error(
                TypeError::ContractImport(import_text(statement), statement.get_help_data()),
            )),
            Lang::Module {
                name, body, help_data, ..
            } => {
                let module = module_block(name, body, help_data, &file_uses, &mut errors);
                contract.extend(Contract {
                    modules: vec![module],
                    ..Contract::default()
                });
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

/// A `module m { … }` block: types, signatures and `use spec::…;`. Anything else is `T063`,
/// an import of a module of `TypR/` `T067`.
fn module_block(
    name: &str,
    body: &[Lang],
    help_data: &HelpData,
    file_uses: &[Lang],
    errors: &mut Vec<TypRError>,
) -> ModuleContract {
    let mut module = ModuleContract {
        name: name.to_string(),
        types: Vec::new(),
        uses: file_uses.to_vec(),
        promises: Vec::new(),
        help_data: help_data.clone(),
    };
    for item in body {
        match item {
            Lang::Alias { .. } => module.types.push(publish(item)),
            Lang::Signature {
                identifier,
                target_type,
                help_data,
                ..
            } => module.promises.push(Promise {
                name: identifier.get_name(),
                signature: target_type.clone(),
                help_data: help_data.clone(),
                statement: item.clone(),
            }),
            Lang::Comment { .. } | Lang::Empty(_) => {}
            u if is_contract_use(u) => {
                if !module.uses.iter().any(|e| use_key(e) == use_key(u)) {
                    module.uses.push(u.clone());
                }
            }
            Lang::ModuleImport { .. } | Lang::UseModule { .. } => errors.push(TypRError::type_error(
                TypeError::ContractImport(import_text(item), item.get_help_data()),
            )),
            Lang::Let {
                variable, help_data, ..
            } => errors.push(TypRError::type_error(TypeError::ContractBody(
                format!("{}::{}", name, name_of(variable)),
                help_data.clone(),
            ))),
            other => errors.push(TypRError::type_error(TypeError::ContractBody(
                format!("{}::{}", name, other.simple_print()),
                other.get_help_data(),
            ))),
        }
    }
    module
}

/// A type of a module block, made public: it is the API of `spec::m`.
fn publish(alias: &Lang) -> Lang {
    match alias {
        Lang::Alias { .. } => {
            let mut public = alias.clone();
            if let Lang::Alias { is_public, .. } = &mut public {
                *is_public = true;
            }
            public
        }
        other => other.clone(),
    }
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
            let Lang::Alias { target_type, .. } = d else {
                return Vec::new();
            };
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
    topological(declarations.len(), &deps)
        .into_iter()
        .map(|i| declarations[i].clone())
        .collect()
}

/// The program the type checker sees: contract types, `TypR/`, contract tests.
pub fn weave(contract: &Contract, program: Lang) -> Lang {
    if contract.is_empty() {
        return program;
    }
    let help_data = program.get_help_data();
    let mut value: Vec<Lang> = in_dependency_order(&contract.declarations);
    value.extend(contract_root(&contract.modules));
    // The contract's own `use spec::…;` come after `TypR/`, for its tests: an import `TypR/`
    // already makes at the top level is not made twice.
    let program_uses: Vec<String> = statements(&program).into_iter().map(use_key).collect();
    let uses: Vec<Lang> = if contract.tests.is_empty() {
        Vec::new()
    } else {
        contract
            .uses
            .iter()
            .filter(|u| !program_uses.contains(&use_key(u)))
            .cloned()
            .collect()
    };
    match program {
        Lang::Lines { value: body, .. } => value.extend(body),
        other => value.push(other),
    }
    value.extend(uses);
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
    let mut errors: Vec<TypRError> = declared_types(&statements(program))
        .into_iter()
        .filter(|(name, _)| promised.contains(name))
        .map(|(name, help_data)| TypRError::type_error(TypeError::ContractRedeclared(name, help_data)))
        .collect();
    // A module of `TypR/` that declares a type its block declares: the type is `spec::m::T`.
    for statement in statements(program) {
        let Lang::Module { name, body, .. } = statement else {
            continue;
        };
        let Some(block) = contract.modules.iter().find(|m| &m.name == name) else {
            continue;
        };
        let block_types: Vec<String> = declared_types(&block.types.iter().collect::<Vec<_>>())
            .into_iter()
            .map(|(n, _)| n)
            .collect();
        errors.extend(
            declared_types(&body.iter().collect::<Vec<_>>())
                .into_iter()
                .filter(|(n, _)| block_types.contains(n))
                .map(|(n, h)| TypRError::type_error(TypeError::ContractRedeclared(format!("{name}::{n}"), h))),
        );
    }
    errors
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
        if !found.iter().any(|t| same_signature(&promise.signature, t)) {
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
    errors.extend(verify_modules(contract, program, context));
    errors
}

/// Whether a definition has exactly the promised type. A signature (`@f: (int) -> int;`)
/// names no parameter (they are numbered `a`, `b`, …), so parameter names are not compared;
/// everything else is, exactly (decision 0033).
fn same_signature(promised: &Type, found: &Type) -> bool {
    match (promised, found) {
        (Type::Function(p_args, p_ret, _), Type::Function(f_args, f_ret, _)) => {
            p_args.len() == f_args.len()
                && p_args
                    .iter()
                    .zip(f_args)
                    .all(|(p, f)| same_signature(&p.get_type(), &f.get_type()))
                && same_signature(p_ret, f_ret)
        }
        _ => promised == found,
    }
}

/// The module blocks that promise members: module `m` exists at the top level of `TypR/`, and
/// each promise is a public member of exactly the promised type, both reduced in the module's
/// own context.
fn verify_modules(contract: &Contract, program: &Lang, context: &Context) -> Vec<TypRError> {
    let mut errors = Vec::new();
    let modules: Vec<&str> = statements(program)
        .into_iter()
        .filter_map(|s| match s {
            Lang::Module { name, .. } => Some(name.as_str()),
            _ => None,
        })
        .collect();
    for block in &contract.modules {
        // A block with types only promises nothing about `TypR/`: it describes `spec::m`.
        if block.promises.is_empty() {
            continue;
        }
        if !modules.contains(&block.name.as_str()) {
            errors.push(TypRError::type_error(TypeError::ContractModuleMissing(
                block.name.clone(),
                block.help_data.clone(),
            )));
            continue;
        }
        let Ok(Type::Module(public, private, _)) = context.get_type_from_variable(&Var::from_name(&block.name)) else {
            continue;
        };
        let inner = context.get_module_inner_context(&block.name).unwrap_or(context);
        for promise in &block.promises {
            let full = format!("{}::{}", block.name, promise.name);
            match public.iter().find(|a| a.get_argument_str() == promise.name) {
                Some(member) => {
                    let promised = reduce_type(inner, &promise.signature);
                    let found = member.get_type();
                    if !same_signature(&promised, &found) && !same_signature(&promise.signature, &found) {
                        errors.push(TypRError::type_error(TypeError::ContractMismatch(
                            full,
                            promise.signature.clone(),
                            found,
                            promise.help_data.clone(),
                        )));
                    }
                }
                None if private.contains(&promise.name) => errors.push(TypRError::type_error(
                    TypeError::ContractPrivate(full, promise.help_data.clone()),
                )),
                None => errors.push(TypRError::type_error(TypeError::ContractMissing(
                    full,
                    promise.signature.clone(),
                    promise.help_data.clone(),
                ))),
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
    fn parameter_names_are_not_part_of_the_promise() {
        let program = "let distance <- fn(x: Meters, y: Meters): int { x + y };";
        assert_eq!(codes(CONTRACT, program), Vec::<&str>::new());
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
        let alone = standalone(
            &contract,
            parse_from_string("type Pair <- [2, Circle];\n", "spec/pair.spec.ty"),
        );
        let checked = typing_with_errors(&Context::default(), &alone);
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
        // Checking `coords.spec.ty` alone: the other file's `Circle` needs this file's `Coords`.
        let circle = split(&parse_from_string(
            "type Circle <- list { position: Coords };\n",
            "spec/circle.spec.ty",
        ))
        .0;
        let alone = standalone(
            &circle,
            parse_from_string("type Coords <- [2, int];\n", "spec/coords.spec.ty"),
        );
        let checked = typing_with_errors(&Context::default(), &alone);
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
    }

    const COORDS: &str = "module coords {\n  type Coords <- [2, int];\n  @origin: () -> Coords;\n  @shift: (Coords, Coords) -> Coords;\n};\n";

    fn coords_module(body: &str) -> String {
        format!("module coords {{\n  use spec::coords::Coords;\n{body}\n}};\n")
    }

    const CONFORMING_COORDS: &str = "  @pub let origin <- fn(): Coords { [0, 0] };\n  @pub let shift <- fn(p: Coords, q: Coords): Coords { p + q };";

    #[test]
    fn a_module_that_conforms_to_its_block_passes() {
        assert_eq!(codes(COORDS, &coords_module(CONFORMING_COORDS)), Vec::<&str>::new());
    }

    #[test]
    fn a_missing_module_or_member_is_t065() {
        assert_eq!(codes(COORDS, "let x <- 1;"), vec!["T065"]);
        let only_origin = "  @pub let origin <- fn(): Coords { [0, 0] };";
        assert_eq!(codes(COORDS, &coords_module(only_origin)), vec!["T065"]);
    }

    #[test]
    fn a_block_with_types_only_needs_no_module() {
        let contract = "module object {\n  type Object <- list { objectId: char };\n};\n";
        let program = "use spec::object::Object;\nlet o <- Object:{ objectId: \"a\" };\n";
        assert_eq!(codes(contract, program), Vec::<&str>::new());
    }

    #[test]
    fn a_module_member_of_another_type_is_t066() {
        let body = "  @pub let origin <- fn(): Coords { [0, 0] };\n  @pub let shift <- fn(p: Coords): Coords { p };";
        assert_eq!(codes(COORDS, &coords_module(body)), vec!["T066"]);
    }

    #[test]
    fn a_private_promised_member_is_t068() {
        let body =
            "  @pub let origin <- fn(): Coords { [0, 0] };\n  let shift <- fn(p: Coords, q: Coords): Coords { p + q };";
        assert_eq!(codes(COORDS, &coords_module(body)), vec!["T068"]);
    }

    #[test]
    fn redeclaring_a_block_type_in_the_module_is_t064() {
        let program = "module coords {\n  type Coords <- [2, int];\n  @pub let origin <- fn(): Coords { [0, 0] };\n  @pub let shift <- fn(p: Coords, q: Coords): Coords { p + q };\n};\n";
        assert!(codes(COORDS, program).contains(&"T064"), "{:?}", codes(COORDS, program));
    }

    #[test]
    fn block_types_are_reached_through_spec_from_any_module() {
        let contract = format!("{COORDS}use spec::coords::Coords;\nmodule circle {{\n  type Circle <- list {{ id: char, position: Coords }};\n  @make: (char) -> Circle;\n}};\n");
        let program = format!(
            "{}module circle {{\n  use spec::circle::Circle;\n  @pub let make <- fn(id: char): Circle {{ Circle:{{ id: id, position: [0, 0] }} }};\n}};\n",
            coords_module(CONFORMING_COORDS)
        );
        assert_eq!(codes(&contract, &program), Vec::<&str>::new());
    }

    #[test]
    fn a_block_with_a_body_or_an_import_is_rejected() {
        let contract = "module coords {\n  mod other;\n  let f <- fn(): int { 1 };\n};\n";
        let (_, errors) = split(&parse_from_string(contract, "spec/a.spec.ty"));
        let mut found: Vec<&str> = errors
            .iter()
            .map(|e| match e {
                TypRError::Type(t) => t.code(),
                _ => "other",
            })
            .collect();
        found.sort();
        assert_eq!(found, vec!["T063", "T067"]);
    }

    #[test]
    fn a_module_block_checks_alone_through_its_stand_in() {
        let file = parse_from_string(
            &format!("{COORDS}Test {{\n  let p <- coords::shift(coords::origin(), [1, 1]);\n}}\n"),
            "spec/coords.spec.ty",
        );
        let checked = typing_with_errors(&Context::default(), &standalone(&Contract::default(), file));
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
    }

    #[test]
    fn the_codes_are_in_the_registry() {
        for code in ["T063", "T064", "T065", "T066", "T067", "T068"] {
            assert!(crate::components::error_message::typr_error::is_known_code(code));
        }
    }
}
