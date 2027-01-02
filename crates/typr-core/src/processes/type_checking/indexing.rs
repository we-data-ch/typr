//! `x[i]` and `x[[i]]` beyond the built-in arrays (rfcs/0055-indexing-interfaces.md).
//!
//! Arrays and tuples keep their own rules (`typing_array_indexing`): their
//! result depends on the *value* of the index. Everything else goes through the
//! definitions of the program: `x[k]` and `x[[k]]` call `` `[[` `` when `k` is
//! one element, `x[ks]` calls `` `[` `` when `ks` is a vector. The type checker
//! and the transpiler both ask this module, so they cannot disagree.

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::language::operators::Op;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::typing;
use crate::processes::type_checking::{facets, field_access, function_application};

pub const ELEMENT: &str = "`[[`";
pub const SELECTION: &str = "`[`";
pub const ELEMENT_UPDATE: &str = "`[[<-`";

/// What stands between the brackets.
#[derive(Debug, Clone)]
pub struct Index {
    pub members: Vec<Lang>,
    /// Written `x[[i]]`: always one element, never a selection.
    pub double: bool,
}

impl Index {
    /// The parser reads `x[[i]]` as `x` indexed by the array literal `[i]`.
    pub fn of(indexing: &Lang) -> Option<Index> {
        let members = indexing.get_members_if_array()?;
        Some(match members.as_slice() {
            [Lang::Array { value, .. }] => Index {
                members: value.clone(),
                double: true,
            },
            _ => Index { members, double: false },
        })
    }

    /// Whether the index is one vector: `x[1:3]`, `x[mask]`.
    pub fn is_vector(&self, context: &Context) -> bool {
        match self.members.as_slice() {
            [Lang::Integer { .. } | Lang::Char { .. }] => false,
            [member] => matches!(reduce_type(context, &typing(context, member).value), Type::Vec(..)),
            _ => false,
        }
    }

    fn selects(&self, context: &Context) -> bool {
        !self.double && self.is_vector(context)
    }
}

/// Whether `receiver` follows the built-in rules.
fn is_built_in(context: &Context, receiver: &Type) -> bool {
    matches!(
        reduce_type(context, receiver),
        Type::Vec(..)
            | Type::Tuple(..)
            | Type::Refined(..)
            | Type::Any(_)
            | Type::Integer(..)
            | Type::Number(..)
            | Type::Char(..)
            | Type::Boolean(..)
    )
}

/// The signatures of `operator` defined for `receiver`. Those that take any
/// value (`` `[[`: (Any, Any) -> Any ``, R's own) are not definitions for it.
fn definitions(context: &Context, receiver: &Type, operator: &str) -> Vec<FunctionType> {
    if let Some(methods) = facets::interface_facet(context, receiver) {
        return methods
            .iter()
            .filter(|m| m.get_argument_str() == operator)
            .filter_map(|m| FunctionType::try_from(m.get_type()).ok())
            .collect();
    }
    if matches!(receiver, Type::Generic(..)) || is_built_in(context, receiver) {
        return Vec::new();
    }
    let specific: Vec<FunctionType> = Var::from_name(operator)
        .get_functions_from_name(context)
        .into_iter()
        .filter(|f| {
            f.get_first_param()
                .is_some_and(|p| !matches!(reduce_type(context, &p), Type::Any(_) | Type::Generic(..)))
        })
        .collect();
    function_application::filter_by_first_param(&specific, receiver, context)
}

pub fn defines(context: &Context, receiver: &Type, operator: &str) -> bool {
    !definitions(context, receiver, operator).is_empty()
}

/// The operator `x[index]` calls when the program defines it for `receiver`.
pub fn user_operator(context: &Context, receiver: &Type, index: &Index) -> Option<&'static str> {
    if index.members.is_empty() || is_built_in(context, receiver) {
        return None;
    }
    let operator = if index.selects(context) { SELECTION } else { ELEMENT };
    defines(context, receiver, operator).then_some(operator)
}

/// Whether a call to `operator` on `receiver` may return `Any` by declaration.
/// Otherwise an `Any` result means that no definition took the index.
pub fn declares_any(context: &Context, receiver: &Type, operator: &str) -> bool {
    definitions(context, receiver, operator)
        .iter()
        .any(|f| matches!(f.get_return_type(), Type::Any(_)))
}

pub fn call(operator: &str, arguments: Vec<Lang>, h: &HelpData) -> Lang {
    Lang::FunctionApp {
        identifier: Box::new(Var::from_name(operator).set_help_data(h.clone()).to_language()),
        arguments,
        help_data: h.clone(),
    }
}

/// `rec[["age"]]` as `rec$age`, when `receiver` has named fields. A missing
/// field is left to the definition of `` `[[` ``, if there is one.
pub fn as_field(context: &Context, receiver: &Lang, receiver_type: &Type, index: &Index) -> Option<Lang> {
    let [Lang::Char { value: name, help_data }] = index.members.as_slice() else {
        return None;
    };
    let reduced = match reduce_type(context, receiver_type) {
        Type::Exact(inner, _) => reduce_type(context, &inner),
        other => other,
    };
    let fields = match &reduced {
        Type::Vec(VecType::DataFrame, _, body, _) => facets::record_facet(context, body),
        _ => facets::record_facet(context, &reduced),
    }?;
    if field_access::find_field(&fields, name).is_none() && defines(context, receiver_type, ELEMENT) {
        return None;
    }
    Some(Lang::Operator {
        operator: Op::Dollar(help_data.clone()),
        rhs: Box::new(receiver.clone()),
        lhs: Box::new(Var::from_name(name).set_help_data(help_data.clone()).to_language()),
        help_data: receiver.get_help_data(),
    })
}

/// `list{age: 3}` as `list{age: int}`: an array element can be replaced by any
/// value of its type, not only by the literal it was built with.
pub fn widened_element(typ: Type) -> Type {
    match typ {
        Type::Record(fields, h) => {
            let widen = |f: &ArgumentType| f.clone().set_type(widened_element(f.get_type()));
            Type::Record(fields.iter().map(widen).collect(), h)
        }
        other => other.generalize(),
    }
}

/// What `x[index] <- value` means.
pub enum Write {
    /// Another assignment says the same: `x$age <- value`, or
    /// `` x <- `[[<-`(x, index, value) ``.
    As(Lang),
    /// One element of an array: `x <- set_at(x, i, value)`. R's own `[[<-`
    /// would grow the array with `NA` past its end.
    Element(Lang),
    /// R's `[[<-`, on a tuple or an untyped value.
    Native,
    /// The type cannot be written this way.
    Refused,
}

pub fn write(context: &Context, target: &Lang, value: &Lang) -> Option<Write> {
    let Lang::ArrayIndexing {
        identifier: receiver,
        indexing,
        help_data: h,
    } = target
    else {
        return None;
    };
    let assign = |to: Lang, expression: Lang| Lang::Assign {
        identifier: Box::new(to),
        expression: Box::new(expression),
        help_data: h.clone(),
    };
    let Some(index) = Index::of(indexing).filter(|i| !i.members.is_empty()) else {
        return Some(Write::Refused);
    };
    let receiver_type = typing(context, receiver).value;
    if let Some(field) = as_field(context, receiver, &receiver_type, &index) {
        return Some(Write::As(assign(field, value.clone())));
    }
    if !index.is_vector(context) && defines(context, &receiver_type, ELEMENT_UPDATE) {
        let arguments = std::iter::once((**receiver).clone())
            .chain(index.members)
            .chain([value.clone()])
            .collect();
        return Some(Write::As(assign(
            (**receiver).clone(),
            call(ELEMENT_UPDATE, arguments, h),
        )));
    }
    Some(match (reduce_type(context, &receiver_type), index.members.as_slice()) {
        (Type::Any(_), _) => Write::Native,
        (Type::Tuple(..), [Lang::Integer { .. }]) => Write::Native,
        (Type::Vec(VecType::DataFrame, ..), _) => Write::Refused,
        (Type::Vec(..) | Type::Refined(..), [member]) if !index.is_vector(context) => {
            let position = from_the_end(receiver, member, h).unwrap_or_else(|| member.clone());
            let arguments = vec![(**receiver).clone(), position, value.clone()];
            Write::Element(assign((**receiver).clone(), call("set_at", arguments, h)))
        }
        _ => Write::Refused,
    })
}

/// `-n` counts from the end: `length(x) + 1 - n`.
fn from_the_end(receiver: &Lang, member: &Lang, h: &HelpData) -> Option<Lang> {
    let integer = |value: i32| Lang::Integer {
        value,
        help_data: h.clone(),
    };
    let binary = |operator: Op, left: Lang, right: Lang| Lang::Operator {
        operator,
        rhs: Box::new(left),
        lhs: Box::new(right),
        help_data: h.clone(),
    };
    let offset = match member {
        Lang::Integer { value, .. } if *value < 0 => integer(-value),
        Lang::Neg { value, .. } => (**value).clone(),
        _ => return None,
    };
    let length = call("length", vec![receiver.clone()], h);
    Some(binary(
        Op::Minus(h.clone()),
        binary(Op::Add(h.clone()), length, integer(1)),
        offset,
    ))
}
