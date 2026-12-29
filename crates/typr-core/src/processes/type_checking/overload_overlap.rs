//! Overlap between the declarations of one function.
//!
//! The rule: two overloads whose first parameters accept a common value are
//! refused where the second is declared, unless one first parameter is strictly
//! more specific than the other. The first parameter decides alone because it is
//! the one R's S3 dispatch looks at (decision 0034).
//!
//! Two overloads are also refused when they compile to the same S3 method, since
//! the second definition would silently replace the first: `f(int)` and
//! `f([2, int])` are both `f.integer`, two interfaces both register `f.default`,
//! and all function types share `f.function`.
//!
//! Records are open, so two unrelated records always share values. A *named*
//! record carries its name as an R class, which is enough to dispatch on: two
//! named records are accepted here, and a value that fits both without being
//! either one is reported at the call (`ambiguous_receiver`).

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::{Explained, TypeError};
use crate::components::error_message::typr_error::TypRError;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::type_checking::facets;
use crate::processes::type_checking::flatten_operator_union;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::utils::builder;
use std::collections::HashSet;

/// The error for declaring `name` with type `new` after the overloads already
/// in `context`, if any.
pub fn overlap_error(context: &Context, name: &str, new: &Type, h: &HelpData) -> Option<TypRError> {
    let new_first = new.get_first_parameter()?;
    let bare_name = name.trim_matches('`');
    context.overloads_of(name).find_map(|old| {
        let old_first = old.get_first_parameter()?;
        if same_signature(old, new) {
            return None; // a redefinition: the last one wins, as in R
        }
        let shared = shared_method(context, &old_first, &new_first);
        let (label, help) = if let Some(method) = shared {
            (
                format!("Compiles to the R method `{bare_name}.{method}`, like the previous declaration"),
                "Only the last of the two would exist at run time. Give one of them another name.".to_string(),
            )
        } else if overlaps(context, &old_first, &new_first) && !one_is_more_specific(context, &old_first, &new_first) {
            (
                format!(
                    "Some values are both `{}` and `{}`",
                    old_first.pretty(),
                    new_first.pretty()
                ),
                "Make one first parameter strictly more specific than the other, or merge the two functions."
                    .to_string(),
            )
        } else {
            return None;
        };
        Some(TypRError::type_error(TypeError::OverlappingOverloads(Explained::new(
            format!(
                "'{bare_name}' for `{}` overlaps '{bare_name}' for `{}`",
                new_first.pretty(),
                old_first.pretty()
            ),
            label,
            help,
            h,
        ))))
    })
}

/// An overload of a built-in operator must not take over the S3 method of the
/// values R already handles: `*` on `(int, Money)` compiles to `*.integer`,
/// which would then also receive `2 * 3` (cases/0237).
pub fn builtin_operator_error(context: &Context, name: &str, new: &Type, h: &HelpData) -> Option<TypRError> {
    let new_first = new.get_first_parameter()?;
    let bare_name = name.trim_matches('`');
    let stored = format!("`{bare_name}`");
    let builtins = builtin_operator_signatures(context, &stored);
    if builtins.iter().any(|builtin| same_signature(builtin, new)) {
        return None; // an explicit redefinition
    }
    // A function on a union is bound under the class of each member.
    let members = flatten_operator_union(&reduce_type(context, &new_first));
    let method = builtins
        .iter()
        .filter_map(Type::get_first_parameter)
        .find_map(|builtin| members.iter().find_map(|m| shared_method(context, m, &builtin)))?;
    Some(TypRError::type_error(TypeError::OverlappingOverloads(Explained::new(
        format!(
            "'{bare_name}' for `{}` would replace the built-in '{bare_name}'",
            new_first.pretty()
        ),
        format!("Compiles to the R method `{bare_name}.{method}`, which also receives the built-in operands"),
        "Only the first parameter selects the method. Put your own type first, or use a named function.",
        h,
    ))))
}

/// The signatures `name` has without any definition in the program. Comparisons
/// have none in the standard library: the type checker knows them by itself.
fn builtin_operator_signatures(context: &Context, name: &str) -> Vec<Type> {
    match name {
        "`==`" | "`!=`" | "`<`" | "`>`" | "`<=`" | "`>=`" => [
            builder::integer_type_default(),
            builder::number_type(),
            builder::character_type_default(),
            builder::boolean_type(),
        ]
        .into_iter()
        .map(|t| builder::function_type(&[t.clone(), t], builder::boolean_type()))
        .collect(),
        "`+`" | "`-`" | "`*`" | "`/`" | "`%%`" => {
            let declared: Vec<&Type> = context.overloads_of(name).collect();
            context
                .variables()
                .filter(|(var, typ)| var.get_name() == name && typ.is_function())
                .map(|(_, typ)| typ)
                .filter(|typ| !declared.iter().any(|d| same_signature(d, typ)))
                .cloned()
                .collect()
        }
        _ => vec![],
    }
}

/// A function dispatches on its first parameter. A union of anonymous records
/// gives it nothing to test: `list{a: int} | list{b: char}` share open values.
pub fn undispatchable_union_error(context: &Context, name: &str, first: &Type, h: &HelpData) -> Option<TypRError> {
    let anonymous: Vec<Type> = flatten_operator_union(first)
        .into_iter()
        .filter(|t| matches!(t, Type::Record(..)))
        .collect();
    let clash = anonymous
        .iter()
        .enumerate()
        .any(|(i, a)| anonymous[i + 1..].iter().any(|b| overlaps(context, a, b)));
    clash.then(|| {
        TypRError::type_error(TypeError::UndispatchableUnion(Explained::new(
            format!(
                "The records of `{}` overlap: '{name}' can't tell them apart",
                first.pretty()
            ),
            "This function dispatches on its first parameter",
            "Tag the members (`.A(list{...}) | .B(list{...})`) or name each record with `type`.",
            h,
        )))
    })
}

/// Same parameter types, whatever the parameter names and the return type.
/// Compared as printed: `PartialEq` deems all generics equal.
fn same_signature(a: &Type, b: &Type) -> bool {
    let (Type::Function(pa, _, _), Type::Function(pb, _, _)) = (a, b) else {
        return false;
    };
    pa.len() == pb.len()
        && pa
            .iter()
            .zip(pb.iter())
            .all(|(x, y)| x.get_type().pretty() == y.get_type().pretty())
}

/// The S3 method suffixes a function gets for its first parameter type
/// (`Lang::Let` arm of the transpiler).
fn s3_suffixes(context: &Context, first: &Type) -> HashSet<String> {
    let reduced = reduce_type(context, first);
    if matches!(reduced, Type::Any(_) | Type::Generic(..) | Type::KindedGen(..)) {
        return HashSet::from(["default".to_string()]);
    }
    let mut suffixes = HashSet::from([context.get_class_unquoted(first)]);
    if facets::interface_facet(context, first).is_some() && facets::record_facet(context, first).is_none() {
        suffixes.insert("default".to_string());
    }
    suffixes
}

fn shared_method(context: &Context, a: &Type, b: &Type) -> Option<String> {
    let mut shared: Vec<String> = s3_suffixes(context, a)
        .intersection(&s3_suffixes(context, b))
        .cloned()
        .collect();
    shared.sort();
    shared.into_iter().next()
}

/// `a` is a proper subtype of `b`.
pub fn strictly_more_specific(context: &Context, a: &Type, b: &Type) -> bool {
    a.is_subtype_raw(b, context) && !b.is_subtype_raw(a, context)
}

fn one_is_more_specific(context: &Context, a: &Type, b: &Type) -> bool {
    strictly_more_specific(context, a, b) || strictly_more_specific(context, b, a)
}

/// Whether some value has both types. Errs on the side of "no" for shapes it
/// does not know, so that only a certain overlap is reported.
fn overlaps(context: &Context, a: &Type, b: &Type) -> bool {
    if let (Type::Alias(n1, _, _, _), Type::Alias(n2, _, _, _)) = (a, b) {
        let both_records =
            matches!(reduce_type(context, a), Type::Record(..)) && matches!(reduce_type(context, b), Type::Record(..));
        if n1 != n2 && both_records {
            return false; // told apart by their class
        }
    }
    match (&reduce_type(context, a), &reduce_type(context, b)) {
        (Type::Any(_) | Type::Generic(..), _) | (_, Type::Any(_) | Type::Generic(..)) => true,
        (union @ Type::Operator(TypeOperator::Union, ..), other)
        | (other, union @ Type::Operator(TypeOperator::Union, ..)) => flatten_operator_union(union)
            .iter()
            .any(|member| overlaps(context, member, other)),
        (Type::Interface(..), Type::Interface(..)) => true,
        (ra, rb @ Type::Interface(..)) => ra.is_subtype_raw(rb, context),
        (ra @ Type::Interface(..), rb) => rb.is_subtype_raw(ra, context),
        (Type::Record(f1, _), Type::Record(f2, _)) => !f1.iter().any(|x| {
            f2.iter().any(|y| {
                x.get_argument_str() == y.get_argument_str() && !overlaps(context, &x.get_type(), &y.get_type())
            })
        }),
        (Type::Vec(k1, _, e1, _), Type::Vec(k2, _, e2, _)) => {
            matches!(k1, VecType::DataFrame) == matches!(k2, VecType::DataFrame) && overlaps(context, e1, e2)
        }
        (Type::Tag(n1, b1, _), Type::Tag(n2, b2, _)) => n1 == n2 && overlaps(context, b1, b2),
        (ra, rb) => ra.is_subtype_raw(rb, context) || rb.is_subtype_raw(ra, context),
    }
}

/// `sigs` with every signature placed before the ones it is more specific than.
/// The relative order of unrelated signatures is kept.
pub fn most_specific_first(context: &Context, sigs: &[FunctionType]) -> Vec<FunctionType> {
    let mut sorted: Vec<FunctionType> = Vec::with_capacity(sigs.len());
    for sig in sigs {
        let position = sig.get_first_param().and_then(|first| {
            sorted.iter().position(|other| {
                other
                    .get_first_param()
                    .is_some_and(|o| strictly_more_specific(context, &first, &o))
            })
        });
        sorted.insert(position.unwrap_or(sorted.len()), sig.clone());
    }
    sorted
}

/// Two named records accept `arg`, neither is more specific and `arg` is
/// neither of them: the call has no single answer. Returns the two types.
pub fn ambiguous_receiver(context: &Context, sigs: &[FunctionType], arg: &Type) -> Option<(Type, Type)> {
    if !matches!(reduce_type(context, arg), Type::Record(..)) {
        return None;
    }
    let accepting: Vec<Type> = sigs
        .iter()
        .filter_map(|sig| sig.get_first_param())
        .filter(|p| matches!(p, Type::Alias(..)) && matches!(reduce_type(context, p), Type::Record(..)))
        .filter(|p| arg.is_subtype_raw(p, context))
        .collect();
    let is_named = |p: &Type| matches!((p, arg), (Type::Alias(a, ..), Type::Alias(b, ..)) if a == b);
    if accepting.iter().any(is_named) {
        return None;
    }
    let most_specific: Vec<&Type> = accepting
        .iter()
        .filter(|p| !accepting.iter().any(|q| strictly_more_specific(context, q, p)))
        .collect();
    let first = most_specific.first()?;
    let second = most_specific.iter().find(|p| p.pretty() != first.pretty())?;
    Some(((*first).clone(), (*second).clone()))
}

#[cfg(test)]
mod tests {
    use crate::components::context::Context;
    use crate::processes::parsing::parse_from_string;
    use crate::processes::type_checking::typing_with_errors;

    fn codes(src: &str) -> Vec<&'static str> {
        let ast = parse_from_string(src, "test.ty");
        typing_with_errors(&Context::default(), &ast)
            .get_errors()
            .iter()
            .map(|e| e.code())
            .collect()
    }

    fn pair(a: &str, b: &str) -> Vec<&'static str> {
        codes(&format!(
            "let f <- fn(x: {a}): int {{ 1 }}; let f <- fn(x: {b}): int {{ 2 }};"
        ))
    }

    #[test]
    fn a_scalar_and_its_vector_share_an_s3_method() {
        assert_eq!(pair("int", "[2, int]"), ["T077"]);
        assert_eq!(pair("[#N, num]", "num"), ["T077"]);
    }

    #[test]
    fn overlapping_unions_are_refused_and_a_specific_one_accepted() {
        assert_eq!(pair("int | char", "int | bool"), ["T077"]);
        assert!(pair("int", "int | char").is_empty());
        assert!(pair("int", "char").is_empty());
    }

    #[test]
    fn two_blankets_are_refused() {
        let interfaces = "type Aa <- interface { aa: (Self) -> char }; type Bb <- interface { bb: (Self) -> char };";
        let f = "let f <- fn(x: Aa): int { 1 }; let f <- fn(x: Bb): int { 2 };";
        assert_eq!(codes(&format!("{interfaces} {f}")), ["T077"]);
    }

    #[test]
    fn two_function_types_share_an_s3_method() {
        assert_eq!(pair("(int) -> int", "(char) -> char"), ["T077"]);
        assert_eq!(pair("(A) -> Option<B>", "(A) -> [#N, B]"), ["T077"]);
        assert!(pair("(int) -> int", "int").is_empty());
        assert!(pair("(int) -> int", "T").is_empty());
    }

    #[test]
    fn a_built_in_operator_keeps_its_own_operands() {
        let money = "type Money <- list { c: int };";
        for op in ["+", "-", "*", "/", "%%", "==", "<", ">="] {
            for first in ["int", "num", "[#N, int]", "int | Money"] {
                assert_eq!(
                    codes(&format!(
                        "{money} let `{op}` <- fn(k: {first}, a: Money): Money {{ a }};"
                    )),
                    ["T077"],
                    "{op} on {first}"
                );
            }
            assert!(
                codes(&format!("{money} let `{op}` <- fn(a: Money, k: int): Money {{ a }};")).is_empty(),
                "{op} on Money"
            );
        }
        // Nothing built in adds two strings.
        assert!(codes("let `+` <- fn(a: char, b: char): char { a };").is_empty());
    }

    #[test]
    fn the_same_signature_is_a_redefinition() {
        assert!(pair("int", "int").is_empty());
    }

    #[test]
    fn anonymous_records_that_overlap_need_tags() {
        assert_eq!(
            codes("let f <- fn(x: list { a: int } | list { b: char }): int { 1 };"),
            ["T084"]
        );
    }

    #[test]
    fn an_any_needs_a_turbofish() {
        let f = "let f <- fn(x: int): int { x };";
        assert!(codes(&format!("{f} let g <- fn(u: Any): Any {{ f(u) }};")).contains(&"T080"));
        assert!(codes(&format!("{f} let g <- fn(u: Any): int {{ f<int>(u) }};")).is_empty());
    }

    #[test]
    fn a_union_spread_over_overloads_needs_one_of_its_own() {
        let f = "let f <- fn(x: int): int { 1 }; let f <- fn(x: char): int { 2 };";
        assert!(codes(&format!("{f} let g <- fn(u: int | char): int {{ f(u) }};")).contains(&"T079"));
    }

    #[test]
    fn an_open_overloaded_partial_needs_a_context_or_a_turbofish() {
        let f = "let f <- fn(x: int, k: int): int { x }; let f <- fn(x: char, k: int): int { k };";
        assert_eq!(codes(&format!("{f} let h <- \\f(k = 1);")), ["T081"]);
        assert!(codes(&format!("{f} let h <- \\f<int>(k = 1);")).is_empty());
    }

    #[test]
    fn a_partial_is_not_lifted() {
        let f = "let f <- fn(x: int, k: int): int { x };";
        assert_eq!(codes(&format!("{f} let h <- \\f(k = [1, 2]);")), ["T082"]);
    }

    #[test]
    fn missing_values_are_not_lifted_through_a_total_function() {
        let v = "let v <- [1, NA, 3];";
        assert!(!codes(&format!("let f <- fn(x: int): int {{ x }}; {v} f(v);")).is_empty());
        assert!(codes(&format!("let f <- fn(x: int | na): int {{ 0 }}; {v} f(v);")).is_empty());
    }

    #[test]
    fn dot_calls_and_dollar_reads() {
        let p = "type Pt <- list { x: int }; let p <- Pt:{ x = 1 };";
        assert_eq!(codes(&format!("{p} p.x;")), ["T083"]);
        assert!(codes(&format!("{p} p$x;")).is_empty());
    }

    #[test]
    fn an_embedded_method_competing_with_a_blanket_is_reported() {
        let base = "type Pos <- list { x: int }; let mv <- fn(p: Pos): Pos { p };";
        let blanket = "let mv <- fn(p: T): T { p };";
        let player = "type Player <- list { embed at: Pos, name: char };";
        assert!(codes(&format!("{base} {player}")).is_empty());
        assert_eq!(codes(&format!("{base} {blanket} {player}")).len(), 1);
    }

    #[test]
    fn a_union_satisfies_an_interface_unless_self_is_taken_twice() {
        let one = "type Sh <- interface { sh: (Self) -> char }; let sh <- fn(x: int): char { \"i\" }; \
                   let sh <- fn(x: char): char { \"c\" }; let g <- fn(x: Sh): char { sh(x) };";
        assert!(codes(&format!("{one} let h <- fn(u: int | char): char {{ g(u) }};")).is_empty());
        let two = "type Same <- interface { same: (Self, Self) -> bool }; \
                   let same <- fn(x: int, y: int): bool { true }; let same <- fn(x: char, y: char): bool { true }; \
                   let g <- fn(x: Same): bool { same(x, x) };";
        assert!(!codes(&format!("{two} let h <- fn(u: int | char): bool {{ g(u) }};")).is_empty());
    }
}
