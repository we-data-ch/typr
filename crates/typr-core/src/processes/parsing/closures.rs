//! Implicit closures (rfcs/0050-implicit-closures-and-functional-composition.md).
//!
//! `{ a + b }` in value position is a function of the single lowercase letters
//! it uses, in alphabetical order. Such a letter is always a parameter, even
//! when an enclosing scope binds the same name: only longer names are captured.
//!
//! A brace block read in value position is first wrapped in a provisional
//! `Lang::Lambda` (`value_block`). Where the grammar expects a body rather than
//! a value, `as_block` turns it back into the block; `lower` gives the others
//! their parameters, before anything else sees the AST.

use super::elements::scope;
use super::push_parse_error;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::syntax_error::SyntaxError;
use crate::components::language::argument_value::ArgumentValue;
use crate::components::language::operators::Op;
use crate::components::language::use_lang::UseSelector;
use crate::components::language::Lang;
use crate::components::r#type::Type;
use nom::IResult;
use nom_locate::LocatedSpan;
use std::collections::{BTreeSet, HashSet};

type Span<'a> = LocatedSpan<&'a str, String>;

/// Parameter name marking a provisional closure: not an identifier, so no
/// source program can write it.
const PROVISIONAL: &str = "{";

/// Names bound inside the closure being visited.
pub(crate) type Bound = HashSet<String>;

fn is_implicit_name(name: &str) -> bool {
    name.len() == 1 && name.starts_with(|c: char| c.is_ascii_lowercase())
}

fn variable(name: &str, help_data: HelpData) -> Lang {
    Lang::Variable {
        name: name.to_string(),
        is_opaque: false,
        related_type: Type::Empty(help_data.clone()),
        help_data,
    }
}

/// `scope` as read in value position: a `{ ... }` block may be a closure.
/// Parentheses and blocks without any single-letter name are left alone.
pub(crate) fn value_block(s: Span) -> IResult<Span, Lang> {
    let is_brace = s.fragment().starts_with('{');
    let start: HelpData = s.clone().into();
    let (rest, block) = scope(s)?;
    let mut candidates = BTreeSet::new();
    if is_brace {
        free_letters(&mut block.clone(), &mut Bound::new(), &mut candidates);
    }
    if candidates.is_empty() {
        return Ok((rest, block));
    }
    let mut closure = Lang::Lambda {
        parameters: vec![variable(PROVISIONAL, start.clone())],
        body: Box::new(block),
        help_data: start,
    };
    closure.set_help_data_end(rest.location_offset());
    Ok((rest, closure))
}

fn is_provisional(parameters: &[Lang]) -> bool {
    matches!(parameters, [Lang::Variable { name, .. }] if name == PROVISIONAL)
}

/// The body of a `match` branch or of a `\(...)` lambda: braces there delimit
/// a block, not a closure.
pub(crate) fn as_block(lang: Lang) -> Lang {
    match lang {
        Lang::Lambda { parameters, body, .. } if is_provisional(&parameters) => *body,
        other => other,
    }
}

/// Normalizes every provisional closure of a parsed program and warns about
/// ordinary bindings that use a reserved single-letter name.
pub(crate) fn lower(ast: &mut Lang) {
    match ast {
        Lang::Lambda {
            parameters,
            body,
            help_data,
        } if is_provisional(parameters) => {
            let mut letters = BTreeSet::new();
            free_letters(body, &mut Bound::new(), &mut letters);
            *parameters = letters.iter().map(|name| variable(name, help_data.clone())).collect();
            single_expression(body);
        }
        Lang::Lambda { body, .. } if matches!(body.as_ref(), Lang::Scope { body, .. } if !body.is_empty()) => {
            single_expression(body);
        }
        Lang::Let { variable, .. } => {
            if let Lang::Variable { name, help_data, .. } = variable.as_ref() {
                warn_reserved(name, help_data);
            }
        }
        Lang::ForLoop {
            identifier, help_data, ..
        } => warn_reserved(&identifier.get_name(), help_data),
        _ => (),
    }
    visit_children(ast, &mut Bound::new(), &mut |child, _| lower(child));
}

fn warn_reserved(name: &str, help_data: &HelpData) {
    if is_implicit_name(name) {
        push_parse_error(SyntaxError::ReservedLetterBinding {
            name: name.to_string(),
            help_data: help_data.clone(),
        });
    }
}

/// The body of a closure (implicit or `\(...)`) is one expression: a block of
/// several statements, or a lone declaration, is rejected. A valid block is
/// replaced by its expression.
fn single_expression(body: &mut Box<Lang>) {
    let Lang::Scope {
        body: statements,
        help_data,
    } = body.as_ref()
    else {
        return;
    };
    let mut expressions = statements.iter().filter(|s| !matches!(s, Lang::Comment { .. }));
    match (expressions.next(), expressions.next()) {
        (Some(only), None) if !matches!(only, Lang::Let { .. }) => **body = only.clone(),
        _ => push_parse_error(SyntaxError::ClosureBodyNotExpression(help_data.clone())),
    }
}

/// Collects the single-letter names `lang` reads that nothing binds. Nested
/// closures resolve their own parameters, so they are not entered.
fn free_letters(lang: &mut Lang, bound: &mut Bound, letters: &mut BTreeSet<String>) {
    let mut add = |name: &str, bound: &Bound| {
        if is_implicit_name(name) && !bound.contains(name) {
            letters.insert(name.to_string());
        }
    };
    match lang {
        Lang::Variable { name, .. } => add(name, bound),
        Lang::Lambda { parameters, .. } if is_provisional(parameters) => (),
        // A name in call position is a function (`c(1, 2)`), not a parameter.
        Lang::FunctionApp {
            identifier, arguments, ..
        } => {
            if !matches!(identifier.as_ref(), Lang::Variable { .. }) {
                free_letters(identifier, bound, letters);
            }
            arguments.iter_mut().for_each(|a| free_letters(a, bound, letters));
        }
        Lang::PartialApp { arguments, .. } => arguments.iter_mut().for_each(|a| free_letters(a, bound, letters)),
        // `lhs` is the member of `x.f` / `x$f` (a field or method name).
        Lang::Operator {
            operator: Op::Dot(_) | Op::Dollar(_),
            rhs,
            lhs,
            ..
        } => {
            free_letters(rhs, bound, letters);
            if !matches!(lhs.as_ref(), Lang::Variable { .. }) {
                free_letters(lhs, bound, letters);
            }
        }
        Lang::ConstructorCall {
            fields,
            spread,
            spreads,
            ..
        } => {
            if let Some((module, name, _)) = spread {
                if module.is_empty() {
                    add(name, bound);
                }
            }
            fields
                .iter_mut()
                .for_each(|ArgumentValue(_, v)| free_letters(v, bound, letters));
            spreads.iter_mut().for_each(|s| free_letters(s, bound, letters));
        }
        _ => visit_children(lang, bound, &mut |child, bound| free_letters(child, bound, letters)),
    }
}

/// Calls `f` on every direct sub-expression of `lang`, in the scope it sees.
/// `bound` accumulates across the statements of a block, as `f` extends it.
pub(crate) fn visit_children(lang: &mut Lang, bound: &mut Bound, f: &mut dyn FnMut(&mut Lang, &mut Bound)) {
    match lang {
        Lang::Lines { value, .. } => value.iter_mut().for_each(|l| {
            f(l, bound);
            declare(l, bound);
        }),
        Lang::Scope { body, .. }
        | Lang::Module { body, .. }
        | Lang::Test { value: body, .. }
        | Lang::Sequence { body, .. } => {
            let mut inner = bound.clone();
            body.iter_mut().for_each(|l| {
                f(l, &mut inner);
                declare(l, &mut inner);
            });
        }
        Lang::Function { parameters, body, .. } => {
            let mut inner = bound.clone();
            inner.extend(parameters.iter().map(|p| p.get_argument_str()));
            f(body, &mut inner);
        }
        Lang::Lambda { parameters, body, .. } => {
            let mut inner = bound.clone();
            inner.extend(parameters.iter().filter_map(variable_name));
            f(body, &mut inner);
        }
        Lang::ForLoop {
            identifier,
            expression,
            body,
            ..
        } => {
            f(expression, bound);
            let mut inner = bound.clone();
            inner.insert(identifier.get_name());
            f(body, &mut inner);
        }
        Lang::Match { target, branches, .. } => {
            f(target, bound);
            for (pattern, body) in branches {
                let mut inner = bound.clone();
                pattern_names(pattern, &mut inner);
                f(body, &mut inner);
            }
        }
        Lang::Let { expression, .. } => f(expression, bound),
        Lang::Alias { .. } => (),
        Lang::Array { value, .. }
        | Lang::Tuple { value, .. }
        | Lang::Vector { value, .. }
        | Lang::ArrayConstructorCall { elements: value, .. } => value.iter_mut().for_each(|l| f(l, bound)),
        Lang::List { value, spreads, .. } => {
            value.iter_mut().for_each(|ArgumentValue(_, v)| f(v, bound));
            spreads.iter_mut().for_each(|l| f(l, bound));
        }
        Lang::ConstructorCall { fields, spreads, .. } => {
            fields.iter_mut().for_each(|ArgumentValue(_, v)| f(v, bound));
            spreads.iter_mut().for_each(|l| f(l, bound));
        }
        Lang::DataFrame { value, .. } | Lang::UnionConstructor { fields: value, .. } => {
            value.iter_mut().for_each(|ArgumentValue(_, v)| f(v, bound))
        }
        Lang::FunctionApp {
            identifier, arguments, ..
        }
        | Lang::VecFunctionApp {
            identifier, arguments, ..
        } => {
            f(identifier, bound);
            arguments.iter_mut().for_each(|l| f(l, bound));
        }
        Lang::PartialApp {
            function, arguments, ..
        } => {
            f(function, bound);
            arguments.iter_mut().for_each(|l| f(l, bound));
        }
        Lang::ArrayIndexing {
            identifier: a,
            indexing: b,
            ..
        }
        | Lang::Use {
            lang: a, members: b, ..
        }
        | Lang::WhileLoop {
            condition: a, body: b, ..
        }
        | Lang::Assign {
            identifier: a,
            expression: b,
            ..
        }
        | Lang::Operator { rhs: a, lhs: b, .. }
        | Lang::Union(a, b, _) => {
            f(a, bound);
            f(b, bound);
        }
        Lang::If {
            condition,
            if_block,
            else_block,
            ..
        } => {
            f(condition, bound);
            f(if_block, bound);
            f(else_block, bound);
        }
        Lang::Return { value, .. }
        | Lang::Not { value, .. }
        | Lang::Neg { value, .. }
        | Lang::TestBlock { value, .. }
        | Lang::Loop { body: value, .. }
        | Lang::Tag { value, .. }
        | Lang::KeyValue { value, .. }
        | Lang::ValidatingCast { expression: value, .. }
        | Lang::JSBlock(value, _, _) => f(value, bound),
        Lang::Number { .. }
        | Lang::Integer { .. }
        | Lang::Bool { .. }
        | Lang::Char { .. }
        | Lang::Variable { .. }
        | Lang::Comment { .. }
        | Lang::ModuleImport { .. }
        | Lang::ImportFrom { .. }
        | Lang::Import { .. }
        | Lang::VecBlock { .. }
        | Lang::RBlock { .. }
        | Lang::Library { .. }
        | Lang::Exp { .. }
        | Lang::GenFunc { .. }
        | Lang::Signature { .. }
        | Lang::Attribute { .. }
        | Lang::TypeConstructor { .. }
        | Lang::RFunction { .. }
        | Lang::ExternBlock { .. }
        | Lang::TypePattern { .. }
        | Lang::Break(_)
        | Lang::Next(_)
        | Lang::Null(_)
        | Lang::NA(_)
        | Lang::Empty(_)
        | Lang::Dots(_)
        | Lang::UseModule { .. } => (),
    }
}

fn variable_name(lang: &Lang) -> Option<String> {
    match lang {
        Lang::Variable { name, .. } => Some(name.clone()),
        _ => None,
    }
}

/// Adds the names a statement makes visible to the statements after it.
fn declare(statement: &Lang, bound: &mut Bound) {
    match statement {
        Lang::Let { variable, .. } => bound.extend(variable_name(variable)),
        Lang::Signature { identifier, .. } => {
            bound.insert(identifier.get_name());
        }
        Lang::UseModule {
            selector: UseSelector::Items(items),
            ..
        } => bound.extend(items.iter().map(|i| i.alias.clone().unwrap_or_else(|| i.name.clone()))),
        _ => (),
    }
}

fn pattern_names(pattern: &Lang, bound: &mut Bound) {
    match pattern {
        Lang::Variable { name, .. } => {
            bound.insert(name.clone());
        }
        Lang::TypePattern { variable_name, .. } => {
            bound.insert(variable_name.clone());
        }
        other => {
            let mut other = other.clone();
            visit_children(&mut other, bound, &mut |child, bound| pattern_names(child, bound));
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::components::language::Lang;
    use crate::processes::parsing::parse;

    /// The parameter names of the function bound by the last statement.
    fn parameters(source: &str) -> Option<Vec<String>> {
        let Lang::Lines { value, .. } = parse(source.into()).ast else {
            panic!("a program is a list of statements");
        };
        let Some(Lang::Let { expression, .. }) = value.last() else {
            panic!("expected a final `let`");
        };
        match expression.as_ref() {
            Lang::Lambda { parameters, .. } => Some(parameters.iter().filter_map(super::variable_name).collect()),
            _ => None,
        }
    }

    fn codes(source: &str) -> Vec<&'static str> {
        parse(source.into()).errors.iter().map(|e| e.code()).collect()
    }

    fn names(expected: &[&str]) -> Option<Vec<String>> {
        Some(expected.iter().map(|n| n.to_string()).collect())
    }

    #[test]
    fn parameters_are_alphabetical_and_unique() {
        assert_eq!(parameters("let sum <- { c + a + c };"), names(&["a", "c"]));
    }

    #[test]
    fn a_letter_is_never_captured() {
        assert_eq!(parameters("let n <- 1; let add <- { a + n };"), names(&["a", "n"]));
        assert_eq!(parameters("let n <- 1; let same <- { n };"), names(&["n"]));
        assert_eq!(parameters("let again <- { a + 1 };"), names(&["a"]));
    }

    #[test]
    fn longer_names_are_captured() {
        assert_eq!(parameters("let limit <- 1; let below <- { a < limit };"), names(&["a"]));
        assert_eq!(parameters("let limit <- 1; let same <- { limit };"), None);
    }

    #[test]
    fn match_branches_and_lambda_bodies_are_blocks() {
        assert_eq!(
            parameters("let get <- { match b { .Some(x) => { x + a }, .None => { 0 } } };"),
            names(&["a", "b"])
        );
        assert_eq!(parameters("let id <- \\(a) { a };"), names(&["a"]));
        assert!(codes("let id <- \\(a) { a };").is_empty());
    }

    #[test]
    fn functions_and_members_are_not_parameters() {
        assert_eq!(parameters("let pair <- { c(a, b$x) };"), names(&["a", "b"]));
        assert_eq!(parameters("let size <- { a.n() };"), names(&["a"]));
    }

    #[test]
    fn a_nested_closure_owns_its_parameters() {
        assert_eq!(parameters("let outer <- { map(a, { b + 1 }) };"), names(&["a"]));
    }

    #[test]
    fn parentheses_are_not_closures() {
        assert_eq!(parameters("let sum <- (a + 1);"), None);
    }

    #[test]
    fn a_body_is_one_expression() {
        assert_eq!(codes("let bad <- { let out <- a + 1; out };"), vec!["S026"]);
        assert_eq!(codes("let bad <- \\(a) { let out <- a; out };"), vec!["S026"]);
        assert!(codes("let block <- { let out <- 1; out };").is_empty());
    }

    #[test]
    fn a_single_letter_binding_is_reported() {
        assert_eq!(codes("let x <- 1;"), vec!["S027"]);
        assert!(codes("let add <- fn(x: int): int { x };").is_empty());
    }
}
