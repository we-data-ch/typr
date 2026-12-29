#![allow(dead_code)]
pub mod alias_type;
pub mod argument_type;
pub mod array_type;
pub mod function_type;
pub mod generic;
pub mod index;
pub mod intersection_type;
pub mod kind;
pub mod module_type;
pub mod refinement;
pub mod tbool;
pub mod tchar;
pub mod tint;
pub mod tnumber;
pub mod type_category;
pub mod type_operator;
pub mod type_printer;
pub mod type_system;
pub mod union_type;
pub mod vector_type;

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::locatable::Locatable;
use crate::components::language::var::Var;
use crate::components::r#type::alias_type::Alias;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::intersection_type::IntersectionType;
use crate::components::r#type::kind::Kind;
use crate::components::r#type::module_type::ModuleType;
use crate::components::r#type::refinement::{Interval, Length, Measure, Refinement, RefinementSet};
use crate::components::r#type::tbool::Tbool;
use crate::components::r#type::tchar::Tchar;
use crate::components::r#type::tint::Tint;
use crate::components::r#type::tnumber::Tnum;
use crate::components::r#type::type_category::GKind;
use crate::components::r#type::type_category::TypeCategory;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_printer::litteral;
use crate::components::r#type::type_printer::{format, verbose};
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::union_type::UnionType;
use crate::components::r#type::vector_type::VecType;
use crate::processes::parsing::operation_priority::TokenKind;
use crate::processes::parsing::type_token::TypeToken;
use crate::processes::parsing::types::ltype;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::utils::builder;
use serde::{Deserialize, Serialize};
use std::cell::RefCell;
use std::cmp::Ordering;
use std::collections::HashMap;
use std::collections::HashSet;
use std::fmt;
use std::hash::Hash;
use std::hash::Hasher;

thread_local! {
    static SUBTYPE_CACHE: RefCell<HashMap<(Type, Type), bool>> =
        RefCell::new(HashMap::new());
}

fn mentions_rigid(typ: &Type) -> bool {
    let mut found = false;
    crate::processes::type_checking::signature_normalization::visit(typ, &mut |t| {
        found |= matches!(t, Type::Generic(name, _) if is_rigid_name(name));
    });
    found
}

pub fn clear_subtype_cache() {
    SUBTYPE_CACHE.with(|c| c.borrow_mut().clear());
}
use std::str::FromStr;

pub fn generate_arg(num: usize) -> String {
    match num {
        0 => "a",
        1 => "b",
        2 => "c",
        3 => "d",
        4 => "e",
        5 => "f",
        6 => "g",
        7 => "h",
        8 => "i",
        9 => "j",
        10 => "k",
        _ => "overflow",
    }
    .to_string()
}

fn to_string<T: ToString>(v: &[T]) -> String {
    let res = v
        .iter()
        .map(|x| x.to_string())
        .reduce(|acc, x| format!("{}, {}", acc, x))
        .unwrap_or("".to_string());
    format!("[{}]", res)
}

pub fn pretty(hs: HashSet<ArgumentType>) -> String {
    hs.iter()
        .map(|arg_typ| format!("{}: {}", arg_typ.get_argument_str(), arg_typ.get_type().pretty()))
        .collect::<Vec<_>>()
        .join("\n")
}

#[derive(Debug, Clone, Serialize, Deserialize, Eq)]
pub enum Type {
    Number(Tnum, HelpData),
    Integer(Tint, HelpData),
    Boolean(Tbool, HelpData),
    Char(Tchar, HelpData),
    Function(Vec<ArgumentType>, Box<Type>, HelpData),
    Generic(String, HelpData),
    IndexGen(String, HelpData),
    LabelGen(String, HelpData),
    Vec(VecType, Length, Box<Type>, HelpData),
    Record(HashSet<ArgumentType>, HelpData),
    Module(Vec<ArgumentType>, Vec<String>, HelpData),
    Alias(String, Vec<Type>, bool, HelpData), //for opacity
    Tag(String, Box<Type>, HelpData),
    Interface(HashSet<ArgumentType>, HelpData),
    Params(Vec<Type>, HelpData),
    Failed(String, HelpData),
    Opaque(String, HelpData),
    Multi(Box<Type>, HelpData),
    Tuple(Vec<Type>, HelpData),
    If(Box<Type>, Vec<Type>, HelpData),
    Condition(Box<Type>, Box<Type>, Box<Type>, HelpData),
    In(HelpData),
    UnknownFunction(HelpData),
    RClass(HashSet<String>, HelpData),
    Empty(HelpData),
    Operator(TypeOperator, Box<Type>, Box<Type>, HelpData),
    Any(HelpData),
    Variable(String, HelpData),
    Null(HelpData),
    NA(HelpData),
    KindedGen(Kind, String, HelpData),
    // Refinement types. Appended last: the std `.bin` files serialise `Type`
    // by variant index, so existing indices must not move.
    /// `base & properties`, in normal form (see `refinement.rs`).
    Refined(Box<Type>, RefinementSet, HelpData),
    /// A bare property (`length(5)`, `(> 0)`). Parser output only: it must
    /// be folded into a `Refined` by `norm_intersection` and never survive
    /// `reduce_type`.
    Property(Refinement, HelpData),
    /// `Lovable@A`: an implicit generic `A` bounded by an interface (RFC
    /// `interface_generic_unification`). Appended last for the `.bin` layout.
    /// Only meaningful in signatures; the id `_` is anonymous.
    Bounded(String, Box<Type>, HelpData),
    /// `exact list{a: int}` / `exact df[#N]{a: int}`: a closed record or data
    /// frame (RFC `record_bound_generics`). Appended last for the `.bin` layout.
    /// The wrapped type is always a `Record` or a `Vec(DataFrame, ..)`.
    Exact(Box<Type>, HelpData),
}

/// Whether an interface method takes `Self` in more than one parameter.
pub(crate) fn takes_self_twice(method: &ArgumentType) -> bool {
    match method.get_type() {
        Type::Function(params, _, _) => {
            params
                .iter()
                .filter(|p| matches!(p.get_type(), Type::Generic(name, _) if name == "Self"))
                .count()
                > 1
        }
        _ => false,
    }
}

/// Structural fallback for interface-method-set comparison: for every
/// required method in `required`, is there a same-named method in `have`
/// whose function type is compatible *after reducing both sides*? Plain `==`/
/// `is_superset` on the raw `HashSet<ArgumentType>` can spuriously fail when
/// the two signatures were reduced at different points with different
/// recursion depth — e.g. a function exported across a module boundary
/// (`Lang::Module`'s `pub_arg_types`) has its parameter types reduced as
/// part of exporting the whole function, while an interface's own declared
/// methods are exported by reducing the `Interface` as a unit (which does
/// not recurse into its methods' argument types) — so one side ends up with
/// a bare `Record` where the other still has the originating `Alias`.
/// Reducing both sides here, uniformly, at comparison time removes that
/// asymmetry regardless of how each side got to this point.
///
/// Signature compatibility itself is delegated to
/// `interface_satisfaction::signatures_compatible` (contravariant params,
/// covariant return, via `is_subtype`) rather than plain `==`: a candidate
/// declared for a base type (`@view: (int) -> char;`) must still satisfy a
/// `Self`-typed requirement resolved against a literal-typed concrete
/// argument (`Self` bound to `3`, a subtype of `int`) — exact equality would
/// reject that even though the candidate accepts every value the caller
/// could pass.
fn interface_methods_satisfy(
    have: &HashSet<ArgumentType>,
    required: &HashSet<ArgumentType>,
    context: &Context,
) -> bool {
    required.iter().all(|req| {
        have.iter().any(|candidate| {
            candidate.get_argument_str() == req.get_argument_str()
                && crate::processes::type_checking::interface_satisfaction::signatures_compatible(
                    context,
                    &reduce_type(context, &req.get_type()),
                    &reduce_type(context, &candidate.get_type()),
                )
        })
    })
}

/// Like `interface_methods_satisfy`, with `Self` replaced by the type in the
/// requirement instead of the type by `Self` in the candidate. The latter turns
/// `sh: (char) -> char` into `(Self) -> Self`, which no longer answers a
/// required `(Self) -> char`.
fn own_methods_satisfy(typ: &Type, required: &HashSet<ArgumentType>, context: &Context) -> bool {
    let functions = context.get_functions_from_type(typ);
    required.iter().all(|req| {
        functions.iter().any(|(var, candidate)| {
            var.get_name() == req.get_argument_str()
                && candidate.get_first_parameter().is_some_and(|first| {
                    let expected = req
                        .get_type()
                        .replace_function_types(builder::self_generic_type(), first);
                    crate::processes::type_checking::interface_satisfaction::signatures_compatible(
                        context, &expected, candidate,
                    )
                })
        })
    })
}

/// Field-wise record subtyping: every field required by `r2` must exist in
/// `r1` (matched by name) with a subtype. Extra fields in `r1` are allowed —
/// that's the width part `is_superset` already covered.
fn record_fields_subtype(r1: &HashSet<ArgumentType>, r2: &HashSet<ArgumentType>, context: &Context) -> bool {
    r2.iter().all(|f2| {
        r1.iter()
            .any(|f1| f1.get_argument() == f2.get_argument() && f1.get_type().is_subtype_raw(&f2.get_type(), context))
    })
}

/// Field names of a record, or of the element record of a data frame.
fn closed_field_names(t: &Type) -> Option<std::collections::BTreeSet<String>> {
    match t {
        Type::Record(fields, _) => Some(fields.iter().map(|f| f.get_argument_str()).collect()),
        Type::Vec(VecType::DataFrame, _, elem, _) => closed_field_names(elem),
        _ => None,
    }
}

/// Structural type equality that compares generic variables (`Generic`,
/// `IndexGen`, `LabelGen`, `KindedGen`) by exact name instead of `Type`'s
/// loose `PartialEq`, so substituting `Self` never captures unrelated generic
/// parameters like `T` or `U`.
fn exact_same_type(a: &Type, b: &Type) -> bool {
    let same_args = |xs: &[ArgumentType], ys: &[ArgumentType]| -> bool {
        xs.len() == ys.len()
            && xs
                .iter()
                .zip(ys.iter())
                .all(|(x, y)| x.get_argument_str() == y.get_argument_str() && exact_same_type(&x.get_type(), &y.get_type()))
    };
    let same_arg_set = |xs: &HashSet<ArgumentType>, ys: &HashSet<ArgumentType>| -> bool {
        xs.len() == ys.len()
            && xs.iter().all(|x| {
                ys.iter()
                    .any(|y| x.get_argument_str() == y.get_argument_str() && exact_same_type(&x.get_type(), &y.get_type()))
            })
    };
    let same_vec = |xs: &[Type], ys: &[Type]| -> bool {
        xs.len() == ys.len() && xs.iter().zip(ys.iter()).all(|(x, y)| exact_same_type(x, y))
    };
    match (a, b) {
        (Type::Generic(n1, _), Type::Generic(n2, _))
        | (Type::IndexGen(n1, _), Type::IndexGen(n2, _))
        | (Type::LabelGen(n1, _), Type::LabelGen(n2, _)) => n1 == n2,
        (Type::KindedGen(k1, n1, _), Type::KindedGen(k2, n2, _)) => k1 == k2 && n1 == n2,
        (Type::Function(a1, r1, _), Type::Function(a2, r2, _)) => same_args(a1, a2) && exact_same_type(r1, r2),
        (Type::Vec(k1, l1, b1, _), Type::Vec(k2, l2, b2, _)) => {
            let same_len = match (l1, l2) {
                (Length::Sym(t1), Length::Sym(t2)) => exact_same_type(t1, t2),
                (Length::Range(r1), Length::Range(r2)) => r1 == r2,
                _ => false,
            };
            matches!(k1, VecType::DataFrame) == matches!(k2, VecType::DataFrame) && same_len && exact_same_type(b1, b2)
        }
        (Type::Record(s1, _), Type::Record(s2, _)) | (Type::Interface(s1, _), Type::Interface(s2, _)) => {
            same_arg_set(s1, s2)
        }
        (Type::Module(a1, _, _), Type::Module(a2, _, _)) => same_args(a1, a2),
        (Type::Alias(n1, p1, o1, _), Type::Alias(n2, p2, o2, _)) => n1 == n2 && o1 == o2 && same_vec(p1, p2),
        (Type::Tag(n1, i1, _), Type::Tag(n2, i2, _)) => n1 == n2 && exact_same_type(i1, i2),
        (Type::Params(v1, _), Type::Params(v2, _)) | (Type::Tuple(v1, _), Type::Tuple(v2, _)) => same_vec(v1, v2),
        (Type::Multi(i1, _), Type::Multi(i2, _)) | (Type::Exact(i1, _), Type::Exact(i2, _)) => {
            exact_same_type(i1, i2)
        }
        (Type::If(c1, b1, _), Type::If(c2, b2, _)) => exact_same_type(c1, c2) && same_vec(b1, b2),
        (Type::Condition(c1, t1, e1, _), Type::Condition(c2, t2, e2, _)) => {
            exact_same_type(c1, c2) && exact_same_type(t1, t2) && exact_same_type(e1, e2)
        }
        (Type::Operator(op1, a1, b1, _), Type::Operator(op2, a2, b2, _)) => {
            op1 == op2 && exact_same_type(a1, a2) && exact_same_type(b1, b2)
        }
        (Type::Refined(b1, r1, _), Type::Refined(b2, r2, _)) => r1 == r2 && exact_same_type(b1, b2),
        (Type::Bounded(i1, b1, _), Type::Bounded(i2, b2, _)) => i1 == i2 && exact_same_type(b1, b2),
        (
            Type::Number(..)
            | Type::Integer(..)
            | Type::Boolean(..)
            | Type::Char(..)
            | Type::Failed(..)
            | Type::Opaque(..)
            | Type::In(..)
            | Type::UnknownFunction(..)
            | Type::RClass(..)
            | Type::Empty(..)
            | Type::Any(..)
            | Type::Variable(..)
            | Type::Null(..)
            | Type::NA(..)
            | Type::Property(..),
            Type::Number(..)
            | Type::Integer(..)
            | Type::Boolean(..)
            | Type::Char(..)
            | Type::Failed(..)
            | Type::Opaque(..)
            | Type::In(..)
            | Type::UnknownFunction(..)
            | Type::RClass(..)
            | Type::Empty(..)
            | Type::Any(..)
            | Type::Variable(..)
            | Type::Null(..)
            | Type::NA(..)
            | Type::Property(..),
        ) => a == b,
        _ => false,
    }
}

fn is_natively_comparable_primitive(t: &Type) -> bool {
    match t {
        Type::Integer(_, _) | Type::Number(_, _) | Type::Char(_, _) | Type::Boolean(_, _) => true,
        Type::Refined(inner, _, _) | Type::Exact(inner, _) => is_natively_comparable_primitive(inner),
        _ => false,
    }
}

impl TypeSystem for Type {
    fn pretty(&self) -> String {
        format(self)
    }

    fn reduce(&self, context: &Context) -> Type {
        reduce_type(context, self)
    }

    fn reduce_bis(&self, context: &Context) -> Type {
        reduce_type(context, self)
    }

    fn is_subtype(&self, other: &Type, context: &Context) -> (bool, Option<Context>) {
        // The cache key hashes every generic alike and `PartialEq` deems any
        // two generics equal, so `__rigid_1 <: __rigid_0` would be answered by
        // an unrelated earlier `T <: U`. Rigids are distinct unknowns: never
        // cache a query that mentions one.
        if mentions_rigid(self) || mentions_rigid(other) {
            return (self.is_subtype_raw(other, context), None);
        }
        let key = (self.clone(), other.clone());
        let cached = SUBTYPE_CACHE.with(|c| c.borrow().get(&key).copied());
        if let Some(result) = cached {
            return (result, None);
        }
        let result = self.is_subtype_raw(other, context);
        SUBTYPE_CACHE.with(|c| {
            c.borrow_mut().insert(key, result);
        });
        (result, None)
    }

    //main
    fn is_subtype_raw(&self, other: &Type, context: &Context) -> bool {
        match (self, other) {
            (Type::Empty(_), _) => true,
            // Rigid variables (`Lovable@A` in a body) are distinct unknowns:
            // `PartialEq` deems any two generics equal, which must not make
            // `__rigid_0` a subtype of `__rigid_1`.
            (Type::Generic(a, _), Type::Generic(b, _)) if is_rigid_name(a) && is_rigid_name(b) => a == b,
            // `PartialEq` ignores which generic sits inside a composite, so
            // `[#N, __rigid_0] == [#N, __rigid_1]`: compare those structurally.
            (typ1, typ2) if typ1 == typ2 && !(mentions_rigid(typ1) && mentions_rigid(typ2)) => true,
            // `exact R` (RFC record-bound-generics): the same fields as `R`,
            // never more. Two exact types agree on the field names and each
            // field is a subtype; an exact type is still a record for any
            // non-exact target; nothing non-exact is known to be closed.
            (Type::Exact(a, _), Type::Exact(b, _)) => {
                closed_field_names(a) == closed_field_names(b) && a.is_subtype_raw(b, context)
            }
            (Type::Exact(..), Type::Operator(TypeOperator::Union, t1, t2, _)) => {
                self.is_subtype_raw(t1, context) || self.is_subtype_raw(t2, context)
            }
            (Type::Exact(a, _), _) => a.is_subtype_raw(other, context),
            (Type::Operator(TypeOperator::Union, t1, t2, _), Type::Exact(..)) => {
                t1.is_subtype_raw(other, context) && t2.is_subtype_raw(other, context)
            }
            (Type::Alias(_, _, false, _), Type::Exact(..)) => {
                let reduced = self.reduce(context);
                reduced != *self && reduced.is_subtype_raw(other, context)
            }
            (_, Type::Exact(..)) => false,
            // Refined types (plan §Phase 4). Only `Proven` answers `true`: an
            // unproven refinement is never assumed, the boundary check of
            // Phase 5 is what turns it into a runtime obligation. These arms
            // come before the generic `Intersection` ones, which would
            // otherwise ask `t1 <: typ || t2 <: typ` of a bare `Property`.
            (Type::Refined(a, ps, _), Type::Refined(b, qs, _)) => {
                a.is_subtype_raw(b, context) && a.refinements_of().meet(ps).implies(qs)
            }
            (Type::Refined(a, _, _), typ) => a.is_subtype_raw(typ, context),
            (typ, Type::Refined(b, qs, _)) => typ.is_subtype_raw(b, context) && typ.refinements_of().implies(qs),
            (Type::Operator(TypeOperator::Intersection, t1, t2, _), typ) => {
                t1.is_subtype_raw(typ, context) || t2.is_subtype_raw(typ, context)
            }
            (_, Type::Any(_)) => true,
            (Type::Vec(k1, n1, t1, h1), Type::Vec(k2, n2, t2, h2)) => {
                // A data frame is not a vector of records and vice versa:
                // `df[3]{a: int}` never stands for `[3, list{a: int}]`. The
                // other kinds (`Vec`, `Array`, `[N, T]`) stay interchangeable.
                let kind_ok = matches!(k1, VecType::DataFrame) == matches!(k2, VecType::DataFrame);
                let length_ok = match (n1, n2) {
                    // Numeric ranges, or a symbolic length against a range:
                    // interval inclusion (`[#N + 1, T] <: [T] & length(> 0)`).
                    (_, Length::Range(_)) => n1.implies(n2),
                    // A proper range has no index form: it never meets an
                    // index expression.
                    (Length::Range(_), Length::Sym(_)) if n1.as_proper_range().is_some() => false,
                    _ => n1.to_type(h1.clone()).is_subtype_raw(&n2.to_type(h2.clone()), context),
                };
                kind_ok && length_ok && t1.is_subtype_raw(t2, context)
            }
            // A function type is structural: only the arity, the parameter
            // *types* and the return type carry meaning. Parameter names are a
            // writing convenience — `(int) -> int` desugars to `fn(a: int) ->
            // int`, and requiring the implementation to reuse that generated
            // `a` would reject `fn(z: int): int { z }` for no reason.
            (Type::Function(args1, ret_typ1, _), Type::Function(args2, ret_typ2, _)) => {
                // Parameters are contravariant (`g.param <: f.param` for
                // `f <: g`), the return type covariant. Both go through the
                // full relation, so record width, unions and refinements
                // keep working inside a function type.
                args1.len() == args2.len()
                    && args1
                        .iter()
                        .zip(args2.iter())
                        .all(|(p1, p2)| p2.get_type().is_subtype_raw(&p1.get_type(), context))
                    && ret_typ1.is_subtype_raw(ret_typ2, context)
            }
            (_, Type::UnknownFunction(_)) => true,
            (Type::Interface(args1, _), Type::Interface(args2, _)) => {
                use crate::processes::type_checking::interface_satisfaction::{match_interface, needs_matching};
                if needs_matching(self, args2) {
                    args1 == args2 && !args2.iter().any(|m| m.get_type().pretty().contains('\''))
                        || match_interface(context, self, args2).is_ok()
                } else {
                    args1 == args2 || args1.is_superset(args2) || interface_methods_satisfy(args1, args2, context)
                }
            }
            // Every member must implement the interface, and no method may take two
            // `Self`: with `eq: (Self, Self) -> bool`, the two values could come
            // from different members.
            (Type::Operator(TypeOperator::Union, t1, t2, _), Type::Interface(methods, _)) => {
                !methods.iter().any(takes_self_twice)
                    && t1.is_subtype_raw(other, context)
                    && t2.is_subtype_raw(other, context)
            }
            // A rigid variable (`a: Ea@A` in a body) is bounded by an
            // interface: it satisfies an interface iff its bound does
            // (`Context::get_interface_constraint`). `to_interface` below
            // only looks for free functions on the rigid's name and finds
            // none, which kept a rigid from being passed to a call asking
            // for its own bound or one of its super-interfaces (cases/0234).
            // `is_subtype` never caches queries mentioning a rigid.
            (Type::Generic(name, _), Type::Interface(_, _)) if is_rigid_name(name) => context
                .get_interface_constraint(name)
                .is_some_and(|bound| bound.is_subtype_raw(other, context)),
            // Generics to bind (parametrized interface, method generics, or a
            // generic type as candidate): names and equality are not enough.
            (typ, Type::Interface(args2, _))
                if crate::processes::type_checking::interface_satisfaction::needs_matching(typ, args2) =>
            {
                crate::processes::type_checking::interface_satisfaction::match_interface(context, typ, args2).is_ok()
            }
            (typ, Type::Interface(args2, _)) => match typ.to_interface(context) {
                Type::Interface(mut args1, _) => {
                    crate::processes::type_checking::interface_satisfaction::add_wider_methods(
                        context, typ, args2, &mut args1,
                    );
                    &args1 == args2
                        || args1.is_superset(args2)
                        || interface_methods_satisfy(&args1, args2, context)
                        || own_methods_satisfy(typ, args2, context)
                }
                _ => todo!(),
            },
            // Record subtyping: width (`r1` may carry extra fields) *and* depth
            // (each shared field's type need only be a subtype). `is_superset`
            // alone compares fields by equality, which makes a literal-typed
            // field unusable against its base annotation — `:{ f0 = "a" }` has
            // type `list{f0: "a"}` and could never satisfy `list{f0: char}`.
            (Type::Record(r1, _), Type::Record(r2, _)) => {
                r1 == r2 || r1.is_superset(r2) || record_fields_subtype(r1, r2, context)
            }
            (Type::Tag(name1, body1, _h1), Type::Tag(name2, body2, _h2)) => {
                (name1 == name2) && body1.is_subtype_raw(body2, context)
            }
            // A rigid (`Lovable@A` in a body) is chosen by the caller: no type
            // the body builds is known to be one. Only the rigid itself (arm
            // above) and `Any` stand for it (cases/0128).
            (typ, Type::Generic(b, _)) if is_rigid_name(b) => match typ {
                Type::Any(_) => true,
                Type::Operator(TypeOperator::Union, t1, t2, _) => {
                    t1.is_subtype_raw(other, context) && t2.is_subtype_raw(other, context)
                }
                _ => false,
            },
            // Generic subtyping
            (_, Type::Generic(_, _)) => true,
            (Type::Integer(_, _), Type::IndexGen(_, _)) => true,
            (Type::Char(_, _), Type::LabelGen(_, _)) => true,
            (Type::IndexGen(_, _), Type::IndexGen(_, _)) => true,
            (concrete, Type::KindedGen(k, _, _)) if kind::type_kind(concrete) == Some(*k) => true,
            (Type::KindedGen(k1, _, _), Type::KindedGen(k2, _, _)) => k1 == k2,
            // Params subtyping
            (Type::Params(p1, _), Type::Params(p2, _)) => {
                p1.len() == p2.len() && p1.iter().zip(p2.iter()).all(|(t1, t2)| t1.is_subtype_raw(t2, context))
            }
            (Type::RClass(set1, _), Type::RClass(set2, _)) => set1.is_subset(set2),
            // A union is a subtype of `T` when *every* member is. Without this
            // rule an `if`/`else` over literal-typed branches — which unions
            // their types — could never satisfy the base annotation:
            // `let x: num <- if (c) { 1.0 } else { 2.0 };` builds `1 | 2`, and
            // `let x: char <- if (c) { "a" } else { "b" }` builds `"a" | "b"`.
            (Type::Operator(TypeOperator::Union, t1, t2, _), typ) => {
                t1.is_subtype_raw(typ, context) && t2.is_subtype_raw(typ, context)
            }
            (typ, Type::Operator(TypeOperator::Union, t1, t2, _)) => {
                typ.is_subtype_raw(t1, context) || typ.is_subtype_raw(t2, context)
            }
            (Type::Char(t1, _), Type::Char(t2, _)) => t1.is_subtype(t2),
            // Same literal-type rule as `Char`: a singleton (`true`, `3.14`)
            // is a subtype of its base (`bool`, `num`) and of itself only.
            (Type::Boolean(t1, _), Type::Boolean(t2, _)) => t1.is_subtype(t2),
            (Type::Number(t1, _), Type::Number(t2, _)) => t1.is_subtype(t2),
            (Type::Integer(t1, _), Type::Integer(t2, _)) => t1.is_subtype(t2),
            // Same arity required: `zip` alone stops at the shorter list and
            // would accept `tuple{int}` for `tuple{int, int}` and back.
            (Type::Tuple(types1, _), Type::Tuple(types2, _)) => {
                types1.len() == types2.len()
                    && types1
                        .iter()
                        .zip(types2.iter())
                        .all(|(typ1, typ2)| typ1.is_subtype_raw(typ2, context))
            }
            // Empty tuple <: empty record (spec §3.2: tuple{} <: list{})
            (Type::Tuple(ts, _), Type::Record(fs, _)) if ts.is_empty() && fs.is_empty() => true,
            (Type::Record(fs, _), Type::Tuple(ts, _)) if fs.is_empty() && ts.is_empty() => true,
            (typ, Type::Operator(TypeOperator::Intersection, t1, t2, _)) => {
                typ.is_subtype_raw(t1, context) && typ.is_subtype_raw(t2, context)
            }
            // Opaque alias is subtype of original alias (e.g., Addable_ -> Addable)
            (Type::Alias(name1, _, true, _), Type::Alias(name2, _, false, _)) => name1 == &format!("{}_", name2),
            // Reduce non-opaque aliases before comparing
            (_, Type::Alias(_, _, false, _)) => {
                let reduced = other.reduce(context);
                if reduced != *other {
                    self.is_subtype_raw(&reduced, context)
                } else {
                    false
                }
            }
            (Type::Alias(_, _, false, _), _) => {
                let reduced = self.reduce(context);
                if reduced != *self {
                    reduced.is_subtype_raw(other, context)
                } else {
                    false
                }
            }
            _ => false,
        }
    }
}

impl Default for Type {
    fn default() -> Self {
        builder::any_type()
    }
}

impl Locatable for Type {
    fn get_help_data(&self) -> HelpData {
        Type::get_help_data(self)
    }
}

//main
impl Type {
    pub fn is_alias(&self) -> bool {
        matches!(self, Type::Alias(_, _, _, _))
    }

    pub fn to_alias(self, _context: &Context) -> Option<Alias> {
        match self {
            Type::Alias(name, params, opacity, hd) => Some(Alias::new(name, params, opacity, hd)),
            _ => None,
        }
    }

    /// Builds a vector type. `length` is the length slot: `Integer(n)` for a
    /// known length, `Any` for an unsized vector, or an index generic /
    /// index arithmetic (`#N`, `#N+1`). Every construction and every read of
    /// that slot goes through `vec` / `vec_length` so that where
    /// the length lives (today the `Vec` index, eventually `Measure::Length`
    /// in a `Refined`) is decided in one place.
    pub fn vec(kind: VecType, length: Type, elem: Type, help: HelpData) -> Type {
        Type::Vec(kind, Length::from_type(&length), Box::new(elem), help)
    }

    /// The length of a `Vec`, `None` for any other type. Returned by value:
    /// once the length lives in a `Refined` it has to be rebuilt on demand,
    /// not borrowed. Cheap (an index type is a literal or a tiny tree).
    pub fn vec_length(&self) -> Option<Type> {
        match self {
            Type::Vec(_, length, _, help) => Some(length.to_type(help.clone())),
            _ => None,
        }
    }

    /// The element type of a `Vec`.
    pub fn vec_elem(&self) -> Option<&Type> {
        match self {
            Type::Vec(_, _, elem, _) => Some(elem),
            _ => None,
        }
    }

    /// `self` with its length slot replaced when it is a `Vec`; any other
    /// type is returned unchanged.
    pub fn with_vec_length(&self, length: Type) -> Type {
        match self {
            Type::Vec(kind, _, elem, help) => Type::vec(kind.clone(), length, (**elem).clone(), help.clone()),
            t => t.clone(),
        }
    }

    /// A `Vec` whose length is a proper range (`length(> 0)`) reads as
    /// unsized; anything else is returned unchanged. For code that reasons
    /// on the shape of a vector, which a range does not change.
    pub fn without_length_range(self) -> Type {
        match &self {
            Type::Vec(kind, l, elem, help) if l.as_proper_range().is_some() => {
                Type::Vec(kind.clone(), Length::unknown(), elem.clone(), help.clone())
            }
            _ => self,
        }
    }

    /// `self` with its element type replaced when it is a `Vec`.
    pub fn with_vec_elem(&self, elem: Type) -> Type {
        match self {
            Type::Vec(kind, length, _, help) => Type::Vec(kind.clone(), length.clone(), Box::new(elem), help.clone()),
            t => t.clone(),
        }
    }

    pub fn lift(self, max_index: &(VecType, i32)) -> Type {
        match self.clone() {
            Type::Vec(_, i, _, _) if i.as_known() == Some(max_index.1) => self,
            // A parameter that already fixes a length keeps it: lifting only
            // widens scalars and unsized vectors, it must not turn `[2, num]`
            // into `[3, num]` to make a `[3, num]` argument fit.
            Type::Vec(_, Length::Range(iv), _, _) if iv.as_point().is_some() => self,
            // `length(> 0)` and the like constrain the length: not widened.
            Type::Vec(_, i, _, _) if i.as_proper_range().is_some() => self,
            Type::Vec(v, _, t, h) => Type::Vec(v, Length::known(max_index.1), t.clone(), h.clone()),
            t => Type::vec(
                max_index.0.clone(),
                builder::integer_type(max_index.1),
                t.clone(),
                t.get_help_data(),
            ),
        }
    }

    pub fn equal(&self, i: i32) -> bool {
        match self {
            Type::Integer(t, _) => t.equal(i),
            _ => false,
        }
    }
    pub fn is_interface(&self) -> bool {
        matches!(self, Type::Interface(_, _))
    }

    pub fn add_to_context(self, var: Var, context: Context) -> (Type, Context) {
        // Preserve an Empty related_type from the original Var — it signals a local
        // binding (closure, partial app) rather than a parser-generated S3 method.
        // Only override when the Var already carries a concrete type (non-Empty),
        // which means the parser explicitly set it (e.g. `let f <- fn(self: T, …)`).
        let stored_var = if matches!(var.get_type(), Type::Empty(_)) {
            var.clone()
        } else {
            var.clone().set_type(self.clone())
        };
        let cont = context.clone().push_var_type(stored_var, self.clone(), &context);
        self.tuple(&cont)
    }

    pub fn is_function(&self) -> bool {
        matches!(self, Type::Function(_, _, _) | Type::UnknownFunction(_))
    }

    pub fn is_primitive(&self) -> bool {
        matches!(
            self,
            Type::Boolean(_, _)
                | Type::Number(_, _)
                | Type::Integer(_, _)
                | Type::Char(_, _)
                | Type::Null(_)
                | Type::NA(_)
        )
    }

    pub fn get_covariant_type(&self, annotation: &Type, context: &Context) -> Type {
        let reduced_annotation = annotation.reduce(context);
        let reduced_type = self.reduce(context);
        if !annotation.is_empty() {
            if reduced_type.is_subtype(&reduced_annotation, context).0 {
                annotation.clone()
            } else {
                // Return Any type instead of panicking - the error will be collected at typing level
                Type::Any(self.get_help_data())
            }
        } else {
            self.clone()
        }
    }

    pub fn extract_types(&self) -> Vec<Type> {
        match self {
            Type::Function(args, ret, _) => {
                let mut sol = args.iter().map(|arg| arg.get_type()).collect::<Vec<_>>();
                sol.push((**ret).clone());
                sol.push(self.clone());
                sol
            }
            Type::Module(argtypes, _, _) => {
                let mut sol = argtypes.iter().map(|argtype| argtype.get_type()).collect::<Vec<_>>();
                sol.push(self.clone());
                sol
            }
            Type::Interface(_, _) => vec![], // there is a special push for this
            typ => vec![typ.clone()],
        }
    }

    pub fn get_label(&self) -> String {
        match self {
            Type::Char(l, _) => l.to_string(),
            Type::LabelGen(l, _) => l.to_string(),
            _ => panic!("The type {} wasn't a label", self),
        }
    }

    pub fn replace_function_types(self, t1: Type, t2: Type) -> Type {
        match self {
            Type::Function(..) => self.replace_type_recursive(&t1, &t2),
            _ => self,
        }
    }

    /// Recursively replaces occurrences of `from` with `to`, descending into
    /// compound types (generic arguments, records, arrays, unions, tags,
    /// nested functions, etc.) while stopping at `Type::Interface` so an inner
    /// interface's own `Self` is never captured or overwritten.
    fn replace_type_recursive(&self, from: &Type, to: &Type) -> Type {
        if exact_same_type(self, from) {
            return to.clone();
        }
        let go_args = |args: &[ArgumentType]| -> Vec<ArgumentType> {
            args.iter()
                .map(|arg| arg.clone().set_type(arg.get_type().replace_type_recursive(from, to)))
                .collect()
        };
        match self {
            Type::Function(args, ret, h) => {
                Type::Function(go_args(args), Box::new(ret.replace_type_recursive(from, to)), h.clone())
            }
            Type::Vec(vt, len, body, h) => {
                let new_len = match len {
                    Length::Sym(t) => Length::Sym(Box::new(t.replace_type_recursive(from, to))),
                    Length::Range(r) => Length::Range(*r),
                };
                Type::Vec(vt.clone(), new_len, Box::new(body.replace_type_recursive(from, to)), h.clone())
            }
            Type::Record(fields, h) => Type::Record(
                fields
                    .iter()
                    .map(|arg| arg.clone().set_type(arg.get_type().replace_type_recursive(from, to)))
                    .collect(),
                h.clone(),
            ),
            Type::Module(args, exports, h) => Type::Module(go_args(args), exports.clone(), h.clone()),
            Type::Alias(name, params, opaque, h) => Type::Alias(
                name.clone(),
                params.iter().map(|p| p.replace_type_recursive(from, to)).collect(),
                *opaque,
                h.clone(),
            ),
            Type::Tag(name, inner, h) => {
                Type::Tag(name.clone(), Box::new(inner.replace_type_recursive(from, to)), h.clone())
            }
            Type::Params(ts, h) => {
                Type::Params(ts.iter().map(|t| t.replace_type_recursive(from, to)).collect(), h.clone())
            }
            Type::Multi(inner, h) => Type::Multi(Box::new(inner.replace_type_recursive(from, to)), h.clone()),
            Type::Tuple(ts, h) => {
                Type::Tuple(ts.iter().map(|t| t.replace_type_recursive(from, to)).collect(), h.clone())
            }
            Type::If(cond, branches, h) => Type::If(
                Box::new(cond.replace_type_recursive(from, to)),
                branches.iter().map(|t| t.replace_type_recursive(from, to)).collect(),
                h.clone(),
            ),
            Type::Condition(c, t, e, h) => Type::Condition(
                Box::new(c.replace_type_recursive(from, to)),
                Box::new(t.replace_type_recursive(from, to)),
                Box::new(e.replace_type_recursive(from, to)),
                h.clone(),
            ),
            Type::Operator(op, a, b, h) => Type::Operator(
                *op,
                Box::new(a.replace_type_recursive(from, to)),
                Box::new(b.replace_type_recursive(from, to)),
                h.clone(),
            ),
            Type::Refined(base, set, h) => {
                Type::Refined(Box::new(base.replace_type_recursive(from, to)), set.clone(), h.clone())
            }
            Type::Bounded(id, bound, h) => {
                Type::Bounded(id.clone(), Box::new(bound.replace_type_recursive(from, to)), h.clone())
            }
            Type::Exact(inner, h) => Type::Exact(Box::new(inner.replace_type_recursive(from, to)), h.clone()),
            // Stop at `Type::Interface`: an inner interface binds its own `Self`.
            _ => self.clone(),
        }
    }

    pub fn without_embeddings(self) -> Type {
        match self {
            Type::Record(args, h) => {
                let new_args = args.iter().map(|arg| arg.remove_embeddings()).collect();
                Type::Record(new_args, h.clone())
            }
            typ => typ,
        }
    }

    pub fn to_typescript(&self) -> String {
        match self {
            Type::Boolean(_, _) => "boolean".to_string(),
            Type::Integer(_, _) => "number".to_string(),
            Type::Number(_, _) => "number".to_string(),
            Type::Char(_, _) => "string".to_string(),
            Type::Record(body, _) => {
                let res = body
                    .iter()
                    .map(|at| format!("{}: {}", at.get_argument(), at.get_type().to_typescript()))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{{ {} }}", res)
            }
            Type::Vec(_, _size, body, _) => format!("{}[]", body.to_typescript()),
            Type::IndexGen(id, _) => id.to_uppercase(),
            Type::Generic(val, _) => val.to_uppercase(),
            Type::KindedGen(_, name, _) => name.to_uppercase(),
            Type::Function(args, ret, _) => {
                let res = args
                    .iter()
                    .enumerate()
                    .map(|(i, arg)| format!("{}: {}", generate_arg(i), arg.get_type().to_typescript()))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("({}) => {}", res, ret.to_typescript())
            }
            Type::Tag(name, typ, _) => {
                format!("{{ _type: '{}',  _body: {} }}", name, typ.to_typescript())
            }
            Type::Null(_) => "null".to_string(),
            Type::NA(_) => "NA".to_string(),
            Type::Any(_) => "null".to_string(),
            Type::Empty(_) => "null".to_string(),
            Type::Operator(
                TypeOperator::Addition
                | TypeOperator::Substraction
                | TypeOperator::Multiplication
                | TypeOperator::Division,
                _,
                _,
                _,
            ) => "T".to_string(),
            _ => format!("the type: {} is not yet in to_typescript()", self),
        }
    }

    pub fn to_assemblyscript(&self) -> String {
        match self {
            Type::Boolean(_, _) => "bool".to_string(),
            Type::Integer(_, _) => "i32".to_string(),
            Type::Number(_, _) => "f64".to_string(),
            Type::Char(_, _) => "string".to_string(),
            Type::Record(body, _) => {
                let res = body
                    .iter()
                    .map(|at| format!("{}: {}", at.get_argument(), at.get_type().to_typescript()))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("{{ {} }}", res)
            }
            Type::Vec(_, _size, body, _) => format!("{}[]", body.to_typescript()),
            Type::IndexGen(id, _) => id.to_uppercase(),
            Type::Generic(val, _) => val.to_uppercase(),
            Type::KindedGen(_, name, _) => name.to_uppercase(),
            Type::Function(args, ret, _) => {
                let res = args
                    .iter()
                    .enumerate()
                    .map(|(i, arg)| format!("{}: {}", generate_arg(i), arg.get_type().to_typescript()))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("({}) => {}", res, ret.to_typescript())
            }
            Type::Tag(name, typ, _) => {
                format!("{{ _type: '{}',  _body: {} }}", name, typ.to_typescript())
            }
            Type::Null(_) => "null".to_string(),
            Type::NA(_) => "NA".to_string(),
            Type::Any(_) => "null".to_string(),
            Type::Empty(_) => "null".to_string(),
            Type::Operator(
                TypeOperator::Addition
                | TypeOperator::Substraction
                | TypeOperator::Multiplication
                | TypeOperator::Division,
                _,
                _,
                _,
            ) => "T".to_string(),
            _ => format!("the type: {} is not yet in to_typescript()", self),
        }
    }

    pub fn extract_generics(&self) -> Vec<Type> {
        match self {
            Type::Generic(_, _) | Type::IndexGen(_, _) | Type::LabelGen(_, _) | Type::KindedGen(_, _, _) => {
                vec![self.clone()]
            }
            Type::Function(args, ret_typ, _) => args
                .iter()
                .flat_map(|arg| arg.get_type().extract_generics())
                .chain(ret_typ.extract_generics())
                .collect::<HashSet<_>>()
                .into_iter()
                .collect::<Vec<_>>(),
            Type::Vec(_, ind, typ, h) => typ
                .extract_generics()
                .iter()
                .chain(ind.to_type(h.clone()).extract_generics().iter())
                .collect::<HashSet<_>>()
                .into_iter()
                .cloned()
                .collect::<Vec<_>>(),
            Type::Record(v, _) => v
                .iter()
                .flat_map(|argt| [argt.get_argument(), argt.get_type()])
                .flat_map(|typ| typ.extract_generics())
                .collect::<HashSet<_>>()
                .into_iter()
                .collect::<Vec<_>>(),
            Type::Operator(TypeOperator::Union, t1, t2, _) | Type::Operator(TypeOperator::Intersection, t1, t2, _) => {
                t1.extract_generics()
                    .into_iter()
                    .chain(t2.extract_generics())
                    .collect::<HashSet<_>>()
                    .into_iter()
                    .collect::<Vec<_>>()
            }
            Type::Tag(_, inner, _) => inner.extract_generics(),
            Type::Refined(base, _, _) => base.extract_generics(),
            _ => vec![],
        }
    }

    pub fn index_calculation(&self) -> Type {
        match self {
            Type::Operator(TypeOperator::Addition, a, b, _) => a.index_calculation().sum_index(&b.index_calculation()),
            Type::Operator(TypeOperator::Substraction, a, b, _) => {
                a.index_calculation().minus_index(&b.index_calculation())
            }
            Type::Operator(TypeOperator::Multiplication, a, b, _) => {
                a.index_calculation().mul_index(&b.index_calculation())
            }
            Type::Operator(TypeOperator::Division, a, b, _) => a.index_calculation().div_index(&b.index_calculation()),
            Type::Vec(vtype, ind, typ, h) => Type::vec(
                vtype.clone(),
                ind.to_type(h.clone()).index_calculation(),
                typ.index_calculation(),
                h.clone(),
            ),
            Type::Function(args, ret_typ, h) => {
                let new_args = args
                    .iter()
                    .map(|arg| arg.clone().index_calculation())
                    .collect::<Vec<_>>();
                Type::Function(new_args, Box::new(ret_typ.index_calculation()), h.clone())
            }
            _ => self.clone(),
        }
    }

    fn sum_index(&self, i: &Type) -> Type {
        match (self, i) {
            (Type::Integer(a, h), Type::Integer(b, _)) => Type::Integer(*a + *b, h.clone()),
            (Type::Record(a, h), Type::Record(b, _)) => {
                Type::Record(a.iter().chain(b.iter()).cloned().collect::<HashSet<_>>(), h.clone())
            }
            _ => Type::Operator(
                TypeOperator::Addition,
                Box::new(self.clone()),
                Box::new(i.clone()),
                HelpData::default(),
            ), //_ => panic!("Type {} and {} can't be added", self, i)
        }
    }

    fn minus_index(&self, i: &Type) -> Type {
        match (self, i) {
            (Type::Integer(a, h), Type::Integer(b, _)) => Type::Integer(*a - *b, h.clone()),
            _ => panic!("Type {} and {} can't be added", self, i),
        }
    }

    fn mul_index(&self, i: &Type) -> Type {
        match (self, i) {
            (Type::Integer(a, h), Type::Integer(b, _)) => Type::Integer(*a * (*b), h.clone()),
            _ => panic!("Type {} and {} can't be added", self, i),
        }
    }

    fn div_index(&self, i: &Type) -> Type {
        match (self, i) {
            (Type::Integer(a, h), Type::Integer(b, _)) => Type::Integer(*a / (*b), h.clone()),
            _ => panic!("Type {} and {} can't be added", self, i),
        }
    }

    pub fn get_shape(&self) -> Option<String> {
        if let Type::Vec(_, i, t, h) = self {
            match (i.to_type(h.clone()), t.get_shape()) {
                (Type::IndexGen(_, _), _) => Some("dim(===)".to_string()),
                (Type::Integer(j, _), Some(rest)) => Some(format!("{}, {}", j, rest)),
                (Type::Integer(j, _), None) => Some(format!("{}", j)),
                _ => None,
            }
        } else {
            None
        }
    }

    pub fn to_function_type(&self) -> Option<FunctionType> {
        match self {
            Type::Function(args, ret_ty, h) => Some(FunctionType::new(
                VecType::Empty,
                args.clone(),
                (**ret_ty).clone(),
                h.clone(),
            )),
            // RFC 0028: preloaded untyped builtins (`Position`, `t`, `Reduce`,
            // …) carry no declared arity, so they accept any number of
            // arguments — a single variadic `Any` parameter, returning `Any`.
            Type::UnknownFunction(h) => Some(FunctionType::new(
                VecType::Empty,
                vec![ArgumentType::new("...", &builder::any_type()).set_variadic(true)],
                builder::any_type(),
                h.clone(),
            )),
            _ => None,
        }
    }

    pub fn get_type_pattern(&self) -> Option<ArgumentType> {
        if let Type::Record(fields, _) = self {
            (fields.len() == 1).then(|| fields.iter().next().unwrap().clone())
        } else {
            None
        }
    }

    pub fn is_boolean(&self) -> bool {
        match self {
            Type::Boolean(_, _) => true,
            // Branches of an `if` are unioned, and boolean branches now carry
            // their literal type: `if (c) { true } else { false }` is
            // `true | false`, which is still a perfectly good condition.
            Type::Operator(TypeOperator::Union, t1, t2, _) => t1.is_boolean() && t2.is_boolean(),
            _ => false,
        }
    }

    pub fn dependent_type(&self, dep_typ: &Type) -> bool {
        matches!(
            (dep_typ, self),
            (Type::Integer(_, _), Type::IndexGen(_, _)) | (Type::Char(_, _), Type::LabelGen(_, _))
        )
    }

    pub fn pretty2(&self) -> String {
        verbose(self)
    }

    pub fn pretty3(&self) -> String {
        litteral(self)
    }

    pub fn is_tag_or_union(&self) -> bool {
        matches!(self, Type::Tag(_, _, _))
    }

    pub fn is_generic(&self) -> bool {
        matches!(
            self,
            Type::Generic(_, _) | Type::IndexGen(_, _) | Type::LabelGen(_, _) | Type::KindedGen(_, _, _)
        )
    }

    pub fn exact_equality(&self, other: &Type) -> bool {
        match (self, other) {
            (Type::Integer(a, _), Type::Integer(b, _)) => a == b,
            (Type::Char(a, _), Type::Char(b, _)) => a == b,
            (Type::Generic(e1, _), Type::Generic(e2, _)) => e1 == e2,
            (Type::IndexGen(e1, _), Type::IndexGen(e2, _)) => e1 == e2,
            (Type::LabelGen(e1, _), Type::LabelGen(e2, _)) => e1 == e2,
            (Type::KindedGen(k1, e1, _), Type::KindedGen(k2, e2, _)) => k1 == k2 && e1 == e2,
            _ => self == other,
        }
    }

    pub fn for_var(self) -> Type {
        match self.to_owned() {
            Type::Function(p, _r, _h) => {
                if !p.is_empty() {
                    p[0].get_type()
                } else {
                    self
                }
            }
            t => t,
        }
    }

    /// The refinements this type carries, read back from its structure:
    /// the length index of a `Vec` (`[5, int]` is `[int] & length(5)`, D4),
    /// the value of a literal, or the set of an explicit `Refined`.
    pub fn refinements_of(&self) -> RefinementSet {
        match self {
            Type::Vec(_, length, _, _) => {
                let iv = length.bounds();
                // A symbolic length only contributes what it provably has
                // (`#N + 1` is at least 1); `>= 0` is true of every length.
                let informative = match length {
                    Length::Range(_) => !iv.is_full(),
                    Length::Sym(_) => iv != Interval::at_least(0.0),
                };
                if informative {
                    RefinementSet::empty().with(Measure::Length, iv)
                } else {
                    RefinementSet::empty()
                }
            }
            Type::Integer(Tint::Val(n), _) => RefinementSet::empty().with(Measure::Value, Interval::point(*n as f64)),
            Type::Number(Tnum::Val(v), _) => RefinementSet::empty().with(Measure::Value, Interval::point(*v)),
            Type::Refined(base, refs, _) => base.refinements_of().meet(refs),
            _ => RefinementSet::empty(),
        }
    }

    /// `self` without its explicit refinements (`int & (> 0)` gives `int`).
    /// The length index of a `Vec` is part of its structure and is kept.
    pub fn unrefined(&self) -> &Type {
        match self {
            Type::Refined(base, _, _) => base.unrefined(),
            t => t,
        }
    }

    pub fn to_category(&self) -> TypeCategory {
        match self {
            // A refined type dispatches like its base (`Refined <: base`).
            Type::Refined(base, _, _) => base.to_category(),
            Type::Vec(_, _, _, _) => TypeCategory::Array,
            Type::Function(_, _, _) => TypeCategory::Function,
            Type::Record(_, _) => TypeCategory::Record,
            Type::Tuple(_, _) => TypeCategory::Tuple,
            Type::Tag(_, _, _) => TypeCategory::Tag,
            Type::Interface(_, _) => TypeCategory::Interface,
            Type::Boolean(_, _) => TypeCategory::Boolean,
            Type::Number(_, _) => TypeCategory::Number,
            Type::Char(_, _) => TypeCategory::Char,
            Type::Generic(_, _) => TypeCategory::Generic,
            Type::LabelGen(_, _) => TypeCategory::Generic,
            Type::IndexGen(_, _) => TypeCategory::GenericKinded(GKind::Number),
            Type::KindedGen(k, _, _) => TypeCategory::GenericKinded(GKind::from_kind(*k)),
            Type::Bounded(_, bound, _) => bound.to_category(),
            Type::Exact(inner, _) => inner.to_category(),
            Type::Integer(_, _) => TypeCategory::Integer,
            Type::Alias(_, _, false, _) => TypeCategory::Alias,
            Type::Alias(name, _, _, _) => TypeCategory::Opaque(name.clone()),
            Type::Any(_) => TypeCategory::Any,
            Type::Empty(_) => TypeCategory::Empty,
            Type::RClass(_, _) => TypeCategory::RClass,
            Type::UnknownFunction(_) => TypeCategory::RFunction,
            Type::Module(_, _, _) => TypeCategory::Module,
            Type::Null(_) => TypeCategory::Null,
            Type::NA(_) => TypeCategory::Null,
            Type::Operator(TypeOperator::Union, _, _, _) => TypeCategory::Union,
            Type::Operator(TypeOperator::Intersection, _, _, _) => TypeCategory::Intersection,
            Type::Operator(
                TypeOperator::Addition
                | TypeOperator::Substraction
                | TypeOperator::Multiplication
                | TypeOperator::Division,
                _,
                _,
                _,
            ) => TypeCategory::Template,
            Type::Operator(_, _, _, _) => TypeCategory::Operator,
            _ => TypeCategory::Rest,
        }
    }

    // for removing litteral data for Integer, Char, Number and Boolean
    pub fn generalize(self) -> Type {
        match self {
            Type::Integer(Tint::Val(_), h) => Type::Integer(Tint::Unknown, h),
            Type::Char(Tchar::Val(_), h) => Type::Char(Tchar::Unknown, h),
            Type::Number(Tnum::Val(_), h) => Type::Number(Tnum::Unknown, h),
            Type::Boolean(Tbool::Val(_), h) => Type::Boolean(Tbool::Unknown, h),
            t => t,
        }
    }

    fn get_type_shape(&self) -> usize {
        match self {
            Type::Function(v, _, _) => v.len(),
            Type::Tuple(v, _) => v.len(),
            _ => 0,
        }
    }

    pub fn same_shape(&self, other: &Type) -> bool {
        self.get_type_shape() == other.get_type_shape()
    }

    pub fn get_help_data(&self) -> HelpData {
        match self {
            Type::Integer(_, h) => h.clone(),
            Type::Number(_, h) => h.clone(),
            Type::Char(_, h) => h.clone(),
            Type::Boolean(_, h) => h.clone(),
            Type::Function(_, _, h) => h.clone(),
            Type::Generic(_, h) => h.clone(),
            Type::IndexGen(_, h) => h.clone(),
            Type::LabelGen(_, h) => h.clone(),
            Type::Vec(_, _, _, h) => h.clone(),
            Type::Record(_, h) => h.clone(),
            Type::Module(_, _, h) => h.clone(),
            Type::Alias(_, _, _, h) => h.clone(),
            Type::Tag(_, _, h) => h.clone(),
            Type::Interface(_, h) => h.clone(),
            Type::Params(_, h) => h.clone(),
            Type::Failed(_, h) => h.clone(),
            Type::Opaque(_, h) => h.clone(),
            Type::Multi(_, h) => h.clone(),
            Type::Tuple(_, h) => h.clone(),
            Type::If(_, _, h) => h.clone(),
            Type::Condition(_, _, _, h) => h.clone(),
            Type::In(h) => h.clone(),
            Type::UnknownFunction(h) => h.clone(),
            Type::Empty(h) => h.clone(),
            Type::Any(h) => h.clone(),
            Type::RClass(_, h) => h.clone(),
            Type::Operator(_, _, _, h) => h.clone(),
            Type::Variable(_, h) => h.clone(),
            Type::Null(h) => h.clone(),
            Type::NA(h) => h.clone(),
            Type::KindedGen(_, _, h) => h.clone(),
            Type::Bounded(_, _, h) => h.clone(),
            Type::Exact(_, h) => h.clone(),
            Type::Refined(_, _, h) => h.clone(),
            Type::Property(_, h) => h.clone(),
        }
    }

    pub fn set_help_data(self, h2: HelpData) -> Type {
        match self {
            Type::Integer(i, _) => Type::Integer(i, h2),
            Type::Number(n, _) => Type::Number(n, h2),
            Type::Char(a, _) => Type::Char(a, h2),
            Type::Boolean(b, _) => Type::Boolean(b, h2),
            Type::Function(a2, a3, _) => Type::Function(a2, a3, h2),
            Type::Generic(a, _) => Type::Generic(a, h2),
            Type::IndexGen(a, _) => Type::IndexGen(a, h2),
            Type::LabelGen(a, _) => Type::LabelGen(a, h2),
            Type::Vec(vt, a1, a2, _) => Type::Vec(vt, a1, a2, h2),
            Type::Record(a, _) => Type::Record(a, h2),
            Type::Module(a, b, _) => Type::Module(a, b, h2),
            Type::Alias(a1, a2, a3, _) => Type::Alias(a1, a2, a3, h2),
            Type::Tag(a1, a2, _) => Type::Tag(a1, a2, h2),
            Type::Interface(a, _) => Type::Interface(a, h2),
            Type::Params(a, _) => Type::Params(a, h2),
            Type::Failed(a, _) => Type::Failed(a, h2),
            Type::Opaque(a, _) => Type::Opaque(a, h2),
            Type::Multi(a, _) => Type::Multi(a, h2),
            Type::Tuple(a, _) => Type::Tuple(a, h2),
            Type::If(a1, a2, _) => Type::If(a1, a2, h2),
            Type::Condition(a1, a2, a3, _) => Type::Condition(a1, a2, a3, h2),
            Type::In(_) => Type::In(h2),
            Type::UnknownFunction(_) => Type::UnknownFunction(h2),
            Type::Empty(_) => Type::Empty(h2),
            Type::Any(_) => Type::Any(h2),
            Type::RClass(v, _) => Type::RClass(v, h2),
            Type::Operator(op, t1, t2, _) => Type::Operator(op, t1, t2, h2),
            Type::Variable(name, _) => Type::Variable(name, h2),
            Type::Null(_) => Type::Null(h2),
            Type::NA(_) => Type::NA(h2),
            Type::KindedGen(k, a, _) => Type::KindedGen(k, a, h2),
            Type::Bounded(id, b, _) => Type::Bounded(id, b, h2),
            Type::Exact(t, _) => Type::Exact(t, h2),
            Type::Refined(b, r, _) => Type::Refined(b, r, h2),
            Type::Property(p, _) => Type::Property(p, h2),
        }
    }

    pub fn is_empty(&self) -> bool {
        matches!(self, Type::Empty(_))
    }

    pub fn unlift(self) -> Type {
        match self {
            Type::Vec(_, _, t, _) => (*t).clone(),
            a => a.clone(),
        }
    }

    pub fn to_array(&self) -> Option<Array> {
        match self {
            Type::Vec(_, t1, t2, h) => Some(Array {
                index: t1.to_type(h.clone()),
                base_type: (**t2).clone(),
                help_data: h.clone(),
            }),
            _ => None,
        }
    }

    pub fn is_any(&self) -> bool {
        *self == builder::any_type()
    }

    pub fn tuple(self, context: &Context) -> (Type, Context) {
        (self, context.clone())
    }

    pub fn get_index(&self) -> Option<u32> {
        match self {
            Type::Integer(i, _) => Some(i.get_value().map(|x| x as u32).unwrap_or(0_u32)),
            Type::IndexGen(_, _) => Some(0_u32),
            _ => None,
        }
    }

    /// Normalize parameter names in a function type to generated names ("a", "b", …).
    /// This ensures interface method signatures compare equal regardless of the
    /// parameter names used in the original function definition.
    pub fn normalize_fn_param_names(self) -> Type {
        match self {
            Type::Function(params, ret, h) => {
                let new_params = params
                    .iter()
                    .enumerate()
                    .map(|(i, p)| ArgumentType::new(&generate_arg(i), &p.get_type()))
                    .collect();
                Type::Function(new_params, ret, h)
            }
            other => other,
        }
    }

    pub fn to_interface(&self, context: &Context) -> Type {
        match self {
            Type::Interface(_, _) => self.clone(),
            Type::Function(_, _, _) => builder::interface_type(&[("_", builder::unknown_function_type())]),
            typ => {
                let mut function_signatures = context
                    .get_functions_from_type(typ)
                    .iter()
                    .cloned()
                    .map(|(var, typ2)| {
                        // Substitute using the function's own declared first-param
                        // type, not `typ` itself: `get_functions_from_type` may have
                        // matched structurally (reduced forms equal) rather than by
                        // exact identity — e.g. an array literal's element type has
                        // its alias reduced away by `typing_container` before it
                        // ever reaches here. The signature's first param is always
                        // the literal type the function was declared against, so
                        // it's the only reliable anchor for the Self substitution.
                        let self_type = typ2.get_first_parameter().unwrap_or_else(|| typ.clone());
                        let replaced = typ2.replace_function_types(self_type, builder::self_generic_type());
                        (var.get_name(), replaced.normalize_fn_param_names())
                    })
                    .collect::<Vec<_>>();
                // R compares scalar primitives (`int`, `num`, `char`, `bool`)
                // natively via `typing_comparison`, without stdlib function
                // entries (keeping `get_functions_from_name` empty for records so
                // `OperatorNotDefined` still fires for undefined record ops).
                // Expose those built-in comparisons when checking interface
                // satisfaction for primitives and their transparent aliases.
                if is_natively_comparable_primitive(&reduce_type(context, typ)) {
                    let cmp_sig = builder::function_type(
                        &[builder::self_generic_type(), builder::self_generic_type()],
                        builder::boolean_type(),
                    )
                    .normalize_fn_param_names();
                    for op in ["`==`", "`!=`", "`<`", "`<=`", "`>`", "`>=`"] {
                        if !function_signatures.iter().any(|(name, _)| name == op) {
                            function_signatures.push((op.to_string(), cmp_sig.clone()));
                        }
                    }
                }
                builder::interface_type2(&function_signatures)
            }
        }
    }

    fn strict_subtype(&self, other: &Type) -> bool {
        match (self, other) {
            (Type::Empty(_), _) => true,
            (_, Type::Any(_)) => true,
            (typ1, typ2) if typ1 == typ2 => true,
            // Generic subtyping
            (_, Type::Generic(_, _)) => true,
            // Nested function types (a callback parameter, a function-returning
            // return type like `(int) -> ((int) -> int)`) are compared the same
            // structural way as the top-level arm of `is_subtype_raw`: `==`
            // would bring parameter names back into the comparison.
            (Type::Function(args1, ret1, _), Type::Function(args2, ret2, _)) => {
                args1.len() == args2.len()
                    && args1
                        .iter()
                        .zip(args2.iter())
                        .all(|(p1, p2)| p2.get_type().strict_subtype(&p1.get_type()))
                    && ret1.strict_subtype(ret2)
            }
            _ => false,
        }
    }

    pub fn get_first_function_parameter_type(&self, name: &str) -> Option<Type> {
        match self {
            Type::Module(args, _, _) => {
                let res = args.iter().find(|arg_typ| arg_typ.get_argument_str() == name);
                match res {
                    Some(arg_typ) => arg_typ.get_type().get_first_parameter(),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    pub fn get_first_parameter(&self) -> Option<Type> {
        match self {
            Type::Function(args, _, _) => args.iter().next().map(|arg| arg.get_type()),
            _ => None,
        }
    }

    pub fn get_token_type(&self) -> TokenKind {
        TokenKind::Expression
    }

    pub fn get_binding_power(&self) -> i32 {
        0
    }

    pub fn to_module_type(self) -> Result<ModuleType, String> {
        match self {
            Type::Module(args, priv_names, h) => Ok(ModuleType::from((args, priv_names, h))),
            _ => Err(format!("{} can't be turn into a ModuleType", self.pretty())),
        }
    }

    pub fn linearize(self) -> Vec<Type> {
        match self {
            Type::Vec(_, t1, t2, h) => [t1.to_type(h)]
                .iter()
                .chain((*t2).linearize().iter())
                .cloned()
                .collect(),
            other => vec![other],
        }
    }

    /// Inverse of `linearize`: rebuilds a (possibly nested) `Type::Vec` from
    /// `[dim1, dim2, ..., base_type]`, i.e. `[dim1, [dim2, ..., base_type]]`.
    /// Used by scalar/sub-array indexing (I3, audit_type_checking.md) to
    /// reconstruct the *real* remaining element type instead of fabricating
    /// one from the index values.
    pub fn from_linear(mut dims_and_base: Vec<Type>) -> Type {
        match dims_and_base.pop() {
            None => builder::any_type(),
            Some(base) => dims_and_base
                .into_iter()
                .rev()
                .fold(base, |acc, dim| Type::vec(VecType::S3, dim, acc, HelpData::default())),
        }
    }

    pub fn is_upperrank_of(&self, other: &Type) -> bool {
        match (self, other) {
            (Type::Vec(_, _, typ1, _), typ2) => **typ1 == *typ2,
            _ => false,
        }
    }

    pub fn has_generic(&self) -> bool {
        !self.extract_generics().is_empty()
    }

    pub fn has_operation(&self) -> bool {
        false
    }

    pub fn is_reduced(&self) -> bool {
        !self.has_generic() && !self.has_operation()
    }

    /// Help knowing the rank of a parameter according to it's vectorial property
    /// int -> rank: 1, vector type: any, Type int
    /// [3, T] -> rank: 3, vector type: Array, Type T
    pub fn get_size_type(&self) -> (i32, VecType, Type) {
        match self {
            Type::Vec(v, i, t, h) => (
                i.to_type(h.clone()).get_index().unwrap_or(0) as i32,
                v.clone(),
                (**t).clone(),
            ),
            typ => (1, VecType::Empty, typ.clone()),
        }
    }

    /// Recursively collect every `VecType::Named` record-constructor usage in this
    /// type, returning each `(constructor_name, location)`. Used to validate usages
    /// against the declared `typeconstructor` registry.
    pub fn collect_named_constructors(&self) -> Vec<(String, HelpData)> {
        let mut acc = Vec::new();
        self.collect_named_constructors_into(&mut acc);
        acc
    }

    fn collect_named_constructors_into(&self, acc: &mut Vec<(String, HelpData)>) {
        match self {
            Type::Vec(vtype, idx, body, h) => {
                if let VecType::Named(name) = vtype {
                    acc.push((name.clone(), h.clone()));
                }
                idx.to_type(h.clone()).collect_named_constructors_into(acc);
                body.collect_named_constructors_into(acc);
            }
            Type::Function(args, ret, _) => {
                args.iter()
                    .for_each(|a| a.get_type().collect_named_constructors_into(acc));
                ret.collect_named_constructors_into(acc);
            }
            Type::Record(fields, _) | Type::Interface(fields, _) => fields
                .iter()
                .for_each(|a| a.get_type().collect_named_constructors_into(acc)),
            Type::Tag(_, inner, _) | Type::Multi(inner, _) => inner.collect_named_constructors_into(acc),
            Type::Operator(_, a, b, _) => {
                a.collect_named_constructors_into(acc);
                b.collect_named_constructors_into(acc);
            }
            Type::Params(ts, _) | Type::Tuple(ts, _) => ts.iter().for_each(|t| t.collect_named_constructors_into(acc)),
            Type::Alias(_, params, _, _) => params.iter().for_each(|t| t.collect_named_constructors_into(acc)),
            _ => {}
        }
    }

    pub fn is_unknown_function(&self) -> bool {
        matches!(self, Type::UnknownFunction(_))
    }

    pub fn is_vector_of(&self, other: &Type, context: &Context) -> bool {
        let reduced_self = self.reduce(context);
        let reduced_other = other.reduce(context);
        match reduced_self {
            Type::Vec(_, _, t, _) => *t == reduced_other,
            _ => false,
        }
    }
}

pub struct Array {
    pub index: Type,
    pub base_type: Type,
    pub help_data: HelpData,
}

impl From<Vec<Type>> for HelpData {
    fn from(val: Vec<Type>) -> Self {
        if !val.is_empty() {
            val[0].clone().into()
        } else {
            HelpData::default()
        }
    }
}

impl From<Type> for HelpData {
    fn from(val: Type) -> Self {
        val.get_help_data()
    }
}

impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Type::Number(n1, _), Type::Number(n2, _)) => n1 == n2,
            (Type::Integer(i1, _), Type::Integer(i2, _)) => i1 == i2,
            (Type::Boolean(b1, _), Type::Boolean(b2, _)) => b1 == b2,
            (Type::Char(t1, _), Type::Char(t2, _)) => t1 == t2,
            (Type::Function(b1, c1, _), Type::Function(b2, c2, _)) => b1 == b2 && c1 == c2,
            // Flexible generics are all equal (inference of untyped lambdas
            // relies on it); a rigid is only equal to itself. This keeps `Eq`
            // an equivalence consistent with `Hash`.
            (Type::Generic(a, _), Type::Generic(b, _)) => match (is_rigid_name(a), is_rigid_name(b)) {
                (false, false) => true,
                (true, true) => a == b,
                _ => false,
            },
            (Type::IndexGen(_, _), Type::IndexGen(_, _)) => true,
            (Type::LabelGen(_, _), Type::LabelGen(_, _)) => true,
            (Type::KindedGen(k1, _, _), Type::KindedGen(k2, _, _)) => k1 == k2,
            // Kinds are interchangeable, except that a data frame is never
            // equal to a vector of records.
            (Type::Vec(k1, a1, b1, _), Type::Vec(k2, a2, b2, _)) => {
                matches!(k1, VecType::DataFrame) == matches!(k2, VecType::DataFrame) && a1 == a2 && b1 == b2
            }
            (Type::Record(e1, _), Type::Record(e2, _)) => e1 == e2,
            (Type::Alias(a1, b1, c1, _), Type::Alias(a2, b2, c2, _)) => a1 == a2 && b1 == b2 && c1 == c2,
            (Type::Tag(a1, b1, _), Type::Tag(a2, b2, _)) => a1 == a2 && b1 == b2,
            (Type::Interface(e1, _), Type::Interface(e2, _)) => e1 == e2,
            (Type::Params(e1, _), Type::Params(e2, _)) => e1 == e2,
            (Type::Failed(e1, _), Type::Failed(e2, _)) => e1 == e2,
            (Type::Opaque(e1, _), Type::Opaque(e2, _)) => e1 == e2,
            (Type::Multi(e1, _), Type::Multi(e2, _)) => e1 == e2,
            (Type::Tuple(e1, _), Type::Tuple(e2, _)) => e1 == e2,
            (Type::If(a1, b1, _), Type::If(a2, b2, _)) => a1 == a2 && b1 == b2,
            (Type::Condition(a1, b1, c1, _), Type::Condition(a2, b2, c2, _)) => a1 == a2 && b1 == b2 && c1 == c2,
            (Type::In(_), Type::In(_)) => true,
            (Type::Empty(_), Type::Empty(_)) => true,
            (Type::Any(_), Type::Any(_)) => true,
            (Type::RClass(el1, _), Type::RClass(el2, _)) => el1 == el2,
            (Type::Variable(s1, _), Type::Variable(s2, _)) => s1 == s2,
            (Type::Null(_), Type::Null(_)) => true,
            (Type::NA(_), Type::NA(_)) => true,
            (Type::UnknownFunction(_), Type::UnknownFunction(_)) => true,
            (Type::UnknownFunction(_), Type::Empty(_)) => true,
            (Type::Empty(_), Type::UnknownFunction(_)) => true,
            (Type::Operator(TypeOperator::Union, _, _, _), Type::Operator(TypeOperator::Union, _, _, _)) => {
                UnionType::try_from(self.clone()).ok() == UnionType::try_from(other.clone()).ok()
            }
            (
                Type::Operator(TypeOperator::Intersection, _, _, _),
                Type::Operator(TypeOperator::Intersection, _, _, _),
            ) => IntersectionType::try_from(self.clone()).ok() == IntersectionType::try_from(other.clone()).ok(),
            (Type::Operator(op1, a1, b1, _), Type::Operator(op2, a2, b2, _)) => op1 == op2 && a1 == a2 && b1 == b2,
            (Type::Module(a1, _, _), Type::Module(a2, _, _)) => a1 == a2,
            (Type::Refined(b1, r1, _), Type::Refined(b2, r2, _)) => b1 == b2 && r1 == r2,
            (Type::Property(p1, _), Type::Property(p2, _)) => p1 == p2,
            (Type::Bounded(i1, b1, _), Type::Bounded(i2, b2, _)) => i1 == i2 && b1 == b2,
            (Type::Exact(t1, _), Type::Exact(t2, _)) => t1 == t2,
            _ => false,
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::Function(p, r, h) => {
                let p_types: Vec<Type> = p.iter().map(|arg| arg.get_type()).collect();
                write!(f, "({}) -> {}", Type::Params(p_types, h.clone()), r)
            }
            Type::Params(v, _) => {
                let res = v.iter().map(|x| x.to_string()).collect::<Vec<_>>().join(", ");
                write!(f, "{}", res)
            }
            _ => write!(f, "{}", format(self)),
        }
    }
}

// NOTE (B-07): this is a subtype *test* in disguise, not a partial order:
// it never returns `Greater` and is not antisymmetric. Only use it as
// `partial_cmp(..).is_some()`; never sort or key a `BTreeMap` with `Type`.
// main subtype
impl PartialOrd for Type {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        match (self, other) {
            (Type::Empty(_), _) => Some(Ordering::Less),
            (typ1, typ2) if typ1 == typ2 => Some(Ordering::Equal),
            // Array subtyping
            (_, Type::Any(_)) => Some(Ordering::Less),
            (Type::Vec(_, n1, t1, h1), Type::Vec(_, n2, t2, h2)) => {
                (n1.to_type(h1.clone()).partial_cmp(&n2.to_type(h2.clone())).is_some() && t1.partial_cmp(t2).is_some())
                    .then_some(Ordering::Less)
            }
            (Type::Function(args1, ret_typ1, _), Type::Function(args2, ret_typ2, _)) => {
                let args1_types: Vec<Type> = args1.iter().map(|arg| arg.get_type()).collect();
                let args2_types: Vec<Type> = args2.iter().map(|arg| arg.get_type()).collect();
                let ret1 = (**ret_typ1).clone();
                let ret2 = (**ret_typ2).clone();
                let mut all_match = true;
                for (t1, t2) in args1_types.iter().zip(args2_types.iter()) {
                    if t1.partial_cmp(t2).is_none() {
                        all_match = false;
                        break;
                    }
                }
                if all_match && ret1.partial_cmp(&ret2).is_some() {
                    Some(Ordering::Less)
                } else {
                    None
                }
            }
            (Type::Function(_, _, _), Type::UnknownFunction(_)) => Some(Ordering::Less),
            // Interface subtyping
            (Type::Interface(args1, _), Type::Interface(args2, _)) => {
                (args1 == args2 || args1.is_superset(args2)).then_some(Ordering::Less)
            }
            // Record subtyping
            (Type::Record(r1, _), Type::Record(r2, _)) => (r1 == r2 || r1.is_superset(r2)).then_some(Ordering::Less),

            (Type::Tag(name1, body1, _h1), Type::Tag(name2, body2, _h2)) => {
                ((name1 == name2) && body1.partial_cmp(body2).is_some()).then_some(Ordering::Less)
            }

            // Generic subtyping
            (_, Type::Generic(_, _)) => Some(Ordering::Less),
            (Type::Integer(_, _), Type::IndexGen(_, _)) => Some(Ordering::Less),
            (Type::Char(_, _), Type::LabelGen(_, _)) => Some(Ordering::Less),
            (Type::IndexGen(_, _), Type::IndexGen(_, _)) => Some(Ordering::Less),
            (concrete, Type::KindedGen(k, _, _)) if kind::type_kind(concrete) == Some(*k) => Some(Ordering::Less),
            (Type::KindedGen(k1, _, _), Type::KindedGen(k2, _, _)) if k1 == k2 => Some(Ordering::Less),

            // Params subtyping
            (Type::Params(p1, _), Type::Params(p2, _)) => (p1.len() == p2.len()
                && p1.iter().zip(p2.iter()).all(|(t1, t2)| t1.partial_cmp(t2).is_some()))
            .then_some(Ordering::Less),

            (Type::RClass(set1, _), Type::RClass(set2, _)) => set1.is_subset(set2).then_some(Ordering::Less),
            (Type::Char(_, _), Type::Char(_, _)) => Some(Ordering::Less),
            (Type::Integer(_, _), Type::Integer(_, _)) => Some(Ordering::Less),
            (Type::Tuple(types1, _), Type::Tuple(types2, _)) => (types1.len() == types2.len()
                && types1
                    .iter()
                    .zip(types2.iter())
                    .all(|(typ1, typ2)| typ1.partial_cmp(typ2).is_some()))
            .then_some(Ordering::Less),
            (typ, Type::Operator(TypeOperator::Intersection, _, _, _)) => IntersectionType::try_from(other.clone())
                .map(|intersection| {
                    intersection
                        .get_types()
                        .iter()
                        .all(|typ2| typ.partial_cmp(typ2) == Some(Ordering::Less))
                })
                .unwrap_or(false)
                .then_some(Ordering::Less),
            _ => None,
        }
    }
}

impl Hash for Type {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // Utiliser un discriminant pour différencier les variantes
        match self {
            Type::Number(n, _) => {
                0.hash(state);
                n.hash(state);
            }
            Type::Integer(_, _) => 1.hash(state),
            Type::Boolean(b, _) => {
                2.hash(state);
                b.hash(state);
            }
            Type::Char(_, _) => 3.hash(state),
            Type::Function(_, _, _) => 5.hash(state),
            // Rigid names take part in the hash, and `PartialEq` compares them
            // too (`k1 == k2 ⇒ hash(k1) == hash(k2)`): record fields live in
            // `HashSet`s, so `list{a: __rigid_0}` must stay apart from
            // `list{a: __rigid_1}`.
            Type::Generic(name, _) if is_rigid_name(name) => {
                6.hash(state);
                name.hash(state);
            }
            Type::Generic(_, _) => 6.hash(state),
            Type::IndexGen(_, _) => 7.hash(state),
            Type::LabelGen(_, _) => 8.hash(state),
            Type::Vec(_, _, _, _) => 9.hash(state),
            Type::Record(_, _) => 10.hash(state),
            Type::Alias(_, _, _, _) => 11.hash(state),
            Type::Tag(_, _, _) => 12.hash(state),
            Type::Interface(_, _) => 14.hash(state),
            Type::Params(_, _) => 15.hash(state),
            Type::Failed(_, _) => 20.hash(state),
            Type::Opaque(_, _) => 21.hash(state),
            Type::Multi(_, _) => 22.hash(state),
            Type::Tuple(_, _) => 23.hash(state),
            Type::If(_, _, _) => 24.hash(state),
            Type::Condition(_, _, _, _) => 25.hash(state),
            Type::In(_) => 26.hash(state),
            Type::Empty(_) => 27.hash(state),
            Type::Any(_) => 28.hash(state),
            Type::UnknownFunction(_) => 30.hash(state),
            Type::RClass(_, _) => 31.hash(state),
            Type::Module(_, _, _) => 37.hash(state),
            Type::Operator(_, _, _, _) => 38.hash(state),
            Type::Variable(_, _) => 39.hash(state),
            Type::Null(_) => 40.hash(state),
            Type::NA(_) => 41.hash(state),
            Type::KindedGen(k, _, _) => {
                42.hash(state);
                k.hash(state);
            }
            Type::Refined(base, refs, _) => {
                43.hash(state);
                base.hash(state);
                refs.hash(state);
            }
            Type::Property(p, _) => {
                44.hash(state);
                p.hash(state);
            }
            Type::Bounded(id, bound, _) => {
                45.hash(state);
                id.hash(state);
                bound.hash(state);
            }
            Type::Exact(inner, _) => {
                46.hash(state);
                inner.hash(state);
            }
        }
    }
}

pub fn display_types(v: &[Type]) -> String {
    v.iter().map(|x| x.pretty()).collect::<Vec<_>>().join(" | ")
}

impl From<FunctionType> for Type {
    fn from(val: FunctionType) -> Self {
        let args: Vec<ArgumentType> = val
            .get_param_types()
            .iter()
            .enumerate()
            .map(|(i, typ)| {
                let arg_name = generate_arg(i);
                ArgumentType::new(&arg_name, typ)
            })
            .collect();
        Type::Function(args, Box::new(val.get_return_type()), val.get_help_data())
    }
}

#[derive(Debug)]
pub struct ErrorStruct;

impl FromStr for Type {
    type Err = ErrorStruct;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let val = ltype(s.into()).map(|x| x.1).unwrap_or(builder::unknown_function_type());
        Ok(val)
    }
}

impl From<TokenKind> for Type {
    fn from(val: TokenKind) -> Self {
        match val {
            TokenKind::Empty => builder::unknown_function_type(),
            _ => builder::any_type(),
        }
    }
}

impl From<TypeToken> for Type {
    fn from(val: TypeToken) -> Self {
        match val {
            TypeToken::Expression(typ) => typ,
            _ => builder::unknown_function_type(),
        }
    }
}

/// Name prefix given by `Context::fresh_rigid_name`.
pub(crate) fn is_rigid_name(name: &str) -> bool {
    name.starts_with("__rigid_")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::processes::parsing::parse;
    use crate::processes::type_checking::typing;
    use crate::utils::fluent_parser::FluentParser;

    fn rec(fields: &[(&str, Type)]) -> Type {
        let fields: Vec<(String, Type)> = fields.iter().map(|(n, t)| (n.to_string(), t.clone())).collect();
        builder::record_type(&fields)
    }

    fn exact(t: Type) -> Type {
        Type::Exact(Box::new(t), HelpData::default())
    }

    #[test]
    fn test_exact_is_still_a_record() {
        let ctx = Context::default();
        let int = builder::integer_type_default();
        let ab = rec(&[("a", int.clone()), ("b", builder::boolean_type())]);
        let a = rec(&[("a", int.clone())]);
        assert!(exact(ab.clone()).is_subtype(&ab, &ctx).0);
        assert!(
            exact(ab.clone()).is_subtype(&a, &ctx).0,
            "exact keeps width subtyping towards a plain record"
        );
    }

    #[test]
    fn test_plain_record_is_not_exact() {
        let ctx = Context::default();
        let int = builder::integer_type_default();
        let a = rec(&[("a", int.clone())]);
        let ab = rec(&[("a", int), ("b", builder::boolean_type())]);
        assert!(
            !a.is_subtype(&exact(a.clone()), &ctx).0,
            "nothing non-exact is known to be closed"
        );
        assert!(!ab.is_subtype(&exact(a.clone()), &ctx).0);
    }

    #[test]
    fn test_exact_to_exact_needs_same_fields() {
        let ctx = Context::default();
        let int = builder::integer_type_default();
        let a = rec(&[("a", int.clone())]);
        let ab = rec(&[("a", int.clone()), ("b", builder::boolean_type())]);
        assert!(
            !exact(ab.clone()).is_subtype(&exact(a.clone()), &ctx).0,
            "extra field 'b' is not allowed"
        );
        assert!(!exact(a.clone()).is_subtype(&exact(ab), &ctx).0);
        // depth is allowed: `exact list{a: 3}` <: `exact list{a: int}`
        let a3 = rec(&[("a", builder::integer_type(3))]);
        assert!(exact(a3).is_subtype(&exact(a), &ctx).0);
    }

    #[test]
    fn test_exact_union_member_and_data_frame() {
        let ctx = Context::default();
        let int = builder::integer_type_default();
        let a = exact(rec(&[("a", int.clone())]));
        let union = builder::union_type(&[a.clone(), builder::character_type_default()]);
        assert!(a.is_subtype(&union, &ctx).0);
        assert!(!rec(&[("a", int.clone())]).is_subtype(&union, &ctx).0);
        let df = |cols: &[(&str, Type)]| {
            let cols: Vec<(String, Type)> = cols.iter().map(|(n, t)| (n.to_string(), t.clone())).collect();
            exact(builder::dataframe_type(builder::integer_type(2), &cols))
        };
        let a_only = df(&[("a", int.clone())]);
        let a_b = df(&[("a", int), ("b", builder::boolean_type())]);
        assert!(!a_b.is_subtype(&a_only, &ctx).0);
        assert!(a_only.is_subtype(&a_only, &ctx).0);
    }

    /// Regression: `extract_generics` on `Type::Function` used to chain the
    /// literal return type into the result instead of its own extracted
    /// generics, so any concrete (non-generic) function type — e.g.
    /// `(int, int, int) -> int` — was wrongly reported as `has_generic() ==
    /// true`. That false positive made `Context::get_type_anotations()`
    /// skip emitting the `as.FunctionN <- ...` cast for the function's own
    /// auto-registered `FunctionN` alias, while the transpiler still
    /// referenced `as.FunctionN()` at the call site — an "could not find
    /// function as.FunctionN" error at R runtime for any plain typed
    /// function declaration built through the real `typr build` pipeline.
    #[test]
    fn test_concrete_function_type_has_no_generic() {
        let concrete_fn = builder::function_type(
            &[builder::integer_type_default(), builder::integer_type_default()],
            builder::integer_type_default(),
        );
        assert!(
            !concrete_fn.has_generic(),
            "a function type built entirely from concrete types must not be reported as generic"
        );
    }

    /// A generic nested inside the return type (not bare) must still be
    /// found — `extract_generics` recurses into the return type rather than
    /// taking it verbatim.
    #[test]
    fn test_function_type_finds_generic_nested_in_return_type() {
        let generic_t = Type::Generic("T".to_string(), HelpData::default());
        let fn_with_generic_return = builder::function_type(
            &[builder::integer_type_default()],
            builder::array_type(Type::IndexGen("N".to_string(), HelpData::default()), generic_t),
        );
        assert!(
            fn_with_generic_return.has_generic(),
            "a generic nested inside the return type must still be detected"
        );
    }

    #[test]
    fn test_sigil_generics_get_kinded_category() {
        let h = HelpData::default();
        let n = "T".to_string();
        assert_eq!(
            Type::KindedGen(Kind::Record, n.clone(), h.clone()).to_category(),
            TypeCategory::GenericKinded(GKind::Record)
        );
        assert_eq!(
            Type::KindedGen(Kind::Interface, n.clone(), h.clone()).to_category(),
            TypeCategory::GenericKinded(GKind::Interface)
        );
        assert_eq!(
            Type::KindedGen(Kind::String, n.clone(), h.clone()).to_category(),
            TypeCategory::GenericKinded(GKind::String)
        );
        assert_eq!(
            Type::KindedGen(Kind::Boolean, n.clone(), h.clone()).to_category(),
            TypeCategory::GenericKinded(GKind::Boolean)
        );
        // `#N` / IndexGen is the Number-kinded generic category.
        assert_eq!(
            Type::IndexGen(n.clone(), h.clone()).to_category(),
            TypeCategory::GenericKinded(GKind::Number)
        );
        // bare `T` and label generics stay plain Generic.
        assert_eq!(Type::Generic(n.clone(), h.clone()).to_category(), TypeCategory::Generic);
        assert_eq!(Type::LabelGen(n, h).to_category(), TypeCategory::Generic);
    }

    #[test]
    fn test_record_hierarchy1() {
        let p1 = builder::record_type(&[
            ("age".to_string(), builder::integer_type_default()),
            ("name".to_string(), builder::character_type_default()),
        ]);
        let p2 = builder::record_type(&[
            ("name".to_string(), builder::character_type_default()),
            ("age".to_string(), builder::integer_type_default()),
        ]);
        assert_eq!(p1, p2);
    }

    #[test]
    fn test_record_subtyping1() {
        let name = builder::record_type(&[("name".to_string(), builder::character_type_default())]);
        let person = builder::record_type(&[
            ("name".to_string(), builder::character_type_default()),
            ("age".to_string(), builder::integer_type_default()),
        ]);
        assert!(person.is_subtype(&name, &Context::default()).0);
    }

    #[test]
    fn test_type_subtyping1() {
        let t1 = builder::number_type();
        assert!(t1.is_subtype(&t1, &Context::default()).0);
    }

    #[test]
    fn test_interface_and_type_subtyping1() {
        let self_fn_type = builder::function_type(&[builder::self_generic_type()], builder::character_type_default());
        let int_type = builder::integer_type_default();
        let fn_type = builder::function_type(std::slice::from_ref(&int_type), builder::character_type_default());
        let interface = builder::interface_type(&[("view", self_fn_type.clone())]);

        let var = Var::from_name("view").set_type(int_type.clone());
        let ctx = Context::default();
        let context = ctx.clone().push_var_type(var, fn_type, &ctx);

        assert!(int_type.is_subtype(&interface, &context).0);
    }

    #[test]
    fn test_interface_and_type_subtyping2() {
        let self_fn_type = builder::function_type(&[builder::self_generic_type()], builder::character_type_default());
        let int_type = builder::integer_type_default();
        let fn_type = builder::function_type(std::slice::from_ref(&int_type), builder::character_type_default());
        let interface = builder::interface_type(&[("view", self_fn_type.clone())]);

        let var = Var::from_name("view").set_type(int_type.clone());
        let ctx = Context::default();
        let context = ctx
            .clone()
            .push_var_type(var, fn_type, &ctx)
            .push_alias("Model".to_string(), interface.clone());
        let let_expression = parse("let a: Model <- 10;".into()).ast;
        let _ = typing(&context, &let_expression).value;
        assert!(int_type.is_subtype(&interface, &context).0);
    }

    #[test]
    fn test_rigid_satisfies_its_bound_and_interfaces_included_in_it() {
        let ea = builder::interface_type(&[(
            "ma",
            builder::function_type(&[builder::self_generic_type()], builder::integer_type_default()),
        )]);
        let eb = builder::interface_type(&[(
            "mb",
            builder::function_type(&[builder::self_generic_type()], builder::character_type_default()),
        )]);
        let eab = builder::interface_type(&[
            (
                "ma",
                builder::function_type(&[builder::self_generic_type()], builder::integer_type_default()),
            ),
            (
                "mb",
                builder::function_type(&[builder::self_generic_type()], builder::character_type_default()),
            ),
        ]);
        let h = HelpData::default();
        let ctx = Context::default()
            .add_interface_constraint("__rigid_0".to_string(), ea.clone())
            .add_interface_constraint("__rigid_1".to_string(), ea.clone())
            .add_interface_constraint("__rigid_2".to_string(), eab)
            .push_alias("Ea".to_string(), ea.clone());
        let r0 = Type::Generic("__rigid_0".to_string(), h.clone());
        let r1 = Type::Generic("__rigid_1".to_string(), h.clone());
        let r2 = Type::Generic("__rigid_2".to_string(), h.clone());
        let alias_ea = Type::Alias("Ea".to_string(), vec![], false, h);

        assert!(r0.is_subtype(&ea, &ctx).0);
        assert!(r0.is_subtype(&alias_ea, &ctx).0);
        assert!(r0.is_subtype(&r0, &ctx).0);
        assert!(!r0.is_subtype(&eb, &ctx).0);

        assert!(r2.is_subtype(&ea, &ctx).0);
        assert!(r2.is_subtype(&eb, &ctx).0);
        assert!(r2
            .is_subtype(
                &Type::Operator(TypeOperator::Intersection, Box::new(ea), Box::new(eb), HelpData::default()),
                &ctx
            )
            .0);

        // Distinct rigid variables are still distinct unknown types (RFC-0034).
        assert!(!r0.is_subtype(&r1, &ctx).0);
        assert!(!r1.is_subtype(&r0, &ctx).0);
    }

    #[test]
    fn test_replace_function_type() {
        let int_type = builder::integer_type_default();
        let fn_type = builder::function_type(std::slice::from_ref(&int_type), builder::character_type_default());

        let new_type = fn_type.replace_function_types(int_type, builder::self_generic_type());
        assert_eq!(
            new_type,
            builder::function_type(&[builder::self_generic_type()], builder::character_type_default())
        );
    }

    #[test]
    fn test_replace_function_types_nested_in_alias_and_record() {
        let self_t = builder::self_generic_type();
        let rigid = Type::Generic("__RIGID_0".to_string(), HelpData::default());
        let option_self = Type::Alias("Option".to_string(), vec![self_t.clone()], false, HelpData::default());
        let rec_self = builder::record_type(&[
            ("st".to_string(), self_t.clone()),
            ("v".to_string(), builder::integer_type_default()),
        ]);
        let fn_type = builder::function_type(&[self_t.clone(), option_self], rec_self);

        let replaced = fn_type.replace_function_types(self_t, rigid.clone());
        let expected_opt = Type::Alias("Option".to_string(), vec![rigid.clone()], false, HelpData::default());
        let expected_rec = builder::record_type(&[
            ("st".to_string(), rigid.clone()),
            ("v".to_string(), builder::integer_type_default()),
        ]);
        assert_eq!(
            replaced,
            builder::function_type(&[rigid, expected_opt], expected_rec)
        );
    }

    #[test]
    fn test_replace_function_types_preserves_other_generics_and_inner_interface() {
        let self_t = builder::self_generic_type();
        let u_t = Type::Generic("U".to_string(), HelpData::default());
        let rigid = Type::Generic("__RIGID_0".to_string(), HelpData::default());
        let inner_iface = builder::interface_type(&[(
            "bar",
            builder::function_type(std::slice::from_ref(&self_t), builder::integer_type_default()),
        )]);
        let cb = builder::function_type(&[u_t.clone(), builder::integer_type_default()], u_t.clone());
        let fn_type = builder::function_type(&[self_t.clone(), u_t.clone(), cb, inner_iface.clone()], u_t.clone());

        let replaced = fn_type.replace_function_types(self_t, rigid.clone());
        if let Type::Function(args, ret, _) = replaced {
            assert_eq!(args[0].get_type(), rigid);
            assert!(matches!(args[1].get_type(), Type::Generic(ref n, _) if n == "U"));
            assert!(matches!(
                args[2].get_type(),
                Type::Function(ref cb_args, ref cb_ret, _)
                    if matches!(cb_args[0].get_type(), Type::Generic(ref n, _) if n == "U")
                        && matches!(**cb_ret, Type::Generic(ref n, _) if n == "U")
            ));
            assert_eq!(args[3].get_type(), inner_iface);
            assert!(matches!(*ret, Type::Generic(ref n, _) if n == "U"));
        } else {
            panic!("expected Function type");
        }
    }

    #[test]
    fn test_function_subtype_of_unknown_function() {
        let fun = builder::function_type(&[], builder::empty_type());
        let u_fun = builder::unknown_function_type();
        let context = Context::empty();
        assert!(fun.is_subtype(&u_fun, &context).0);
    }

    #[test]
    fn test_array_apply1() {
        // `@apply: ([#N, T], (T) -> U) -> [#N, U]` with `toto: (int) -> bool`
        // should return `[3, bool]` (U bound to toto's return type).
        let fp = FluentParser::new()
            .push("let v1 <- [1, 2, 3];")
            .parse_type_next()
            .push("let toto <- fn(a: int): bool { true };")
            .parse_type_next()
            .push("@apply: ([#N, T], (T) -> U) -> [#N, U];")
            .parse_type_next()
            .push("apply(v1, toto)")
            .parse_type_next();
        assert_eq!(fp.get_last_type(), builder::array_type2(3, builder::boolean_type()));
    }

    #[test]
    fn test_litteral_subtyping1() {
        assert!(
            builder::character_type("hello")
                .is_subtype(&builder::character_type_default(), &Context::empty())
                .0
        );
    }

    #[test]
    fn test_litteral_subtyping2() {
        assert!(
            builder::character_type("hello")
                .is_subtype(&builder::character_type("hello"), &Context::empty())
                .0
        );
    }

    #[test]
    fn test_litteral_union_subtyping1() {
        let my_union = builder::union_type(&[builder::character_type("html"), builder::character_type("h1")]);
        assert!(builder::character_type("h1").is_subtype(&my_union, &Context::empty()).0);
    }

    #[test]
    fn test_litteral_union_subtyping2() {
        let my_union = "\"html\" | \"h1\"".parse::<Type>().unwrap();
        assert!(builder::character_type("h1").is_subtype(&my_union, &Context::empty()).0);
    }

    #[test]
    fn test_litteral_subtyping3() {
        assert!(
            !builder::character_type("html")
                .is_subtype(&builder::character_type("h1"), &Context::empty())
                .0
        );
    }

    #[test]
    fn test_intersection_pretty() {
        let a = builder::record_type(&[("x".to_string(), builder::integer_type_default())]);
        let b = builder::record_type(&[("y".to_string(), builder::character_type_default())]);
        let inter = builder::intersection_type(&[a, b]);
        assert!(matches!(inter, Type::Operator(TypeOperator::Intersection, _, _, _)));
        let pretty = inter.pretty();
        assert!(pretty.contains(" & "));
    }

    #[test]
    fn test_intersection_equality_is_order_independent() {
        let a = builder::integer_type_default();
        let b = builder::character_type_default();
        let ab = builder::intersection_type(&[a.clone(), b.clone()]);
        let ba = builder::intersection_type(&[b, a]);
        assert_eq!(ab, ba);
    }

    #[test]
    fn test_intersection_subtype_self_side() {
        // (Record{x} & Record{y}) <: Record{x}: true if either member is a subtype.
        let a = builder::record_type(&[("x".to_string(), builder::integer_type_default())]);
        let b = builder::record_type(&[("y".to_string(), builder::character_type_default())]);
        let inter = builder::intersection_type(&[a.clone(), b]);
        assert!(inter.is_subtype(&a, &Context::empty()).0);
    }

    #[test]
    fn test_intersection_subtype_right_side() {
        // Record{x, y} <: (Record{x} & Record{y}): true only if subtype of both members.
        let a = builder::record_type(&[("x".to_string(), builder::integer_type_default())]);
        let b = builder::record_type(&[("y".to_string(), builder::character_type_default())]);
        let xy = builder::record_type(&[
            ("x".to_string(), builder::integer_type_default()),
            ("y".to_string(), builder::character_type_default()),
        ]);
        let inter = builder::intersection_type(&[a.clone(), b]);
        assert!(xy.is_subtype(&inter, &Context::empty()).0);
        assert!(!a.is_subtype(&inter, &Context::empty()).0);
    }

    #[test]
    fn test_union_equality_is_order_independent() {
        let a = builder::character_type("html");
        let b = builder::character_type("h1");
        let ab = builder::union_type(&[a.clone(), b.clone()]);
        let ba = builder::union_type(&[b, a]);
        assert_eq!(ab, ba);
    }

    #[test]
    fn test_union_inequality_with_different_members() {
        let a = builder::character_type("html");
        let b = builder::character_type("h1");
        let c = builder::character_type("h2");
        let ab = builder::union_type(&[a.clone(), b]);
        let ac = builder::union_type(&[a, c]);
        assert_ne!(ab, ac);
    }

    fn refined_int(set: RefinementSet) -> Type {
        Type::Refined(
            Box::new(Type::Integer(Tint::Unknown, HelpData::default())),
            set,
            HelpData::default(),
        )
    }
    fn gt(c: f64) -> RefinementSet {
        RefinementSet::single(&Refinement::Gt(refinement::Num::new(c)))
    }

    /// Phase 4: only a *proven* refinement makes a subtype.
    #[test]
    fn refined_subtyping_answers_true_only_when_proven() {
        let ctx = Context::default();
        let int = Type::Integer(Tint::Unknown, HelpData::default());
        let lit = |n| Type::Integer(Tint::Val(n), HelpData::default());
        let (pos, big) = (refined_int(gt(0.0)), refined_int(gt(5.0)));

        assert!(lit(3).is_subtype(&pos, &ctx).0, "3 <: int & (> 0)");
        assert!(!lit(-3).is_subtype(&pos, &ctx).0, "-3 is refuted");
        assert!(!int.is_subtype(&pos, &ctx).0, "int is unknown, so not a subtype");
        assert!(pos.is_subtype(&int, &ctx).0, "Refined <: base");
        assert!(big.is_subtype(&pos, &ctx).0, "(> 5) implies (> 0)");
        assert!(!pos.is_subtype(&big, &ctx).0, "(> 0) does not imply (> 5)");
    }
}
