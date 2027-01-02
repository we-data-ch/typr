//! Missing values in operations (rfcs/0054-missing-values-in-arithmetic.md).
//!
//! An operation is typed as if its operands held no `na`, and its result gets
//! the `| na` back when one of them may hold it. R propagates `NA` by itself:
//! the emitted code does not change.

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::operators::Op;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::Type;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::type_context::TypeContext;
use crate::processes::type_checking::typing;
use crate::utils::builder;

/// `typ` without the `na` of its union, or of the union its elements have.
/// `None` when there is nothing to remove.
pub fn without_na(context: &Context, typ: &Type) -> Option<Type> {
    fn present(context: &Context, typ: &Type, found: &mut bool) -> Option<Type> {
        match reduce_type(context, typ) {
            Type::NA(_) => {
                *found = true;
                None
            }
            Type::Operator(TypeOperator::Union, left, right, h) => {
                match (present(context, &left, found), present(context, &right, found)) {
                    (Some(l), Some(r)) => Some(Type::Operator(TypeOperator::Union, Box::new(l), Box::new(r), h)),
                    (one, other) => one.or(other),
                }
            }
            other => Some(other),
        }
    }
    match reduce_type(context, typ) {
        union @ Type::Operator(TypeOperator::Union, ..) => {
            let mut found = false;
            let rest = present(context, &union, &mut found)?;
            found.then_some(rest)
        }
        Type::Vec(kind, length, elem, h) if !matches!(*elem, Type::Vec(..)) => {
            Some(Type::Vec(kind, length, Box::new(without_na(context, &elem)?), h))
        }
        _ => None,
    }
}

/// `typ` reduced and without its `na`, and whether a value of it may be `na`.
pub fn split_na(context: &Context, typ: &Type) -> (Type, bool) {
    match without_na(context, typ) {
        Some(rest) => (rest, true),
        None => {
            let reduced = reduce_type(context, typ);
            let is_na = matches!(reduced, Type::NA(_));
            (reduced, is_na)
        }
    }
}

/// `T | na`, or `[T | na]` for an array.
pub fn with_na(typ: Type) -> Type {
    match typ {
        Type::Vec(kind, length, elem, h) => Type::Vec(kind, length, Box::new(with_na(*elem)), h),
        typ => builder::union_type(&[typ, Type::NA(HelpData::default())]),
    }
}

/// The element type of the literal `[1.0, na]`: `num | na`, when some elements
/// may be `na` and the others have one primitive type. `None` otherwise.
pub fn element_with_na(context: &Context, types: &[Type]) -> Option<Type> {
    let split: Vec<(Type, bool)> = types.iter().map(|t| split_na(context, t)).collect();
    if !split.iter().any(|(_, na)| *na) {
        return None;
    }
    let mut present = split
        .into_iter()
        .map(|(typ, _)| typ.unrefined().clone().generalize())
        .filter(|typ| !matches!(typ, Type::NA(_)));
    let first = present.next()?;
    let is_scalar = matches!(
        first,
        Type::Integer(..) | Type::Number(..) | Type::Char(..) | Type::Boolean(..)
    );
    (is_scalar && present.all(|typ| typ == first)).then(|| with_na(first))
}

/// `bool | na`.
pub fn is_maybe_bool(context: &Context, typ: &Type) -> bool {
    without_na(context, typ).is_some_and(|rest| rest.is_boolean())
}

/// Why `condition`, of type `typ`, is not one.
pub fn condition_error(context: &Context, condition: &Lang, typ: &Type) -> TypRError {
    let h = condition.get_help_data();
    TypRError::Type(if is_maybe_bool(context, typ) {
        TypeError::ConditionMayBeNa(h)
    } else {
        TypeError::WrongExpression(h)
    })
}

/// Type the operation `expr` again without the `na` of its operands, when that
/// is what made its first typing `tc` fail. The operand types come from the
/// error: typing the operands once more would double the work at each level of
/// a nested expression.
pub fn retry_without_na(context: &Context, expr: &Lang, op: &Op, h: &HelpData, tc: TypeContext) -> TypeContext {
    let name = op.to_string();
    let own = |e: &TypRError| match e {
        TypRError::Type(TypeError::NoMatchingSignature(f, types, _, _))
            if f.trim_matches('`') == name.trim_matches('`') =>
        {
            (types.len() == 2).then(|| types.clone())
        }
        _ => None,
    };
    // The error of the operation itself comes after those of its operands.
    let Some(types) = tc.errors.last().and_then(own) else {
        return tc;
    };
    let operands: Vec<(Type, bool)> = types.iter().map(|t| split_na(context, t)).collect();
    if !operands.iter().any(|(_, na)| *na) || operands.iter().any(|(t, _)| matches!(t, Type::NA(_))) {
        return tc;
    }
    let names = ["typr_left_operand", "typr_right_operand"];
    let scope = names
        .iter()
        .zip(&operands)
        .fold(context.clone(), |scope, (name, (typ, _))| {
            scope.clone().push_var_type(Var::from_name(name), typ.clone(), &scope)
        });
    let call = Lang::FunctionApp {
        identifier: Box::new(
            Var::from_name(&format!("`{name}`"))
                .set_help_data(h.clone())
                .to_language(),
        ),
        arguments: names
            .iter()
            .map(|name| Var::from_name(name).set_help_data(h.clone()).to_language())
            .collect(),
        help_data: h.clone(),
    };
    let result = typing(&scope, &call);
    if !result.errors.is_empty() {
        return tc;
    }
    let mut errors = tc.errors;
    errors.pop();
    TypeContext::new(with_na(result.value), expr.clone(), context.clone()).with_errors(errors)
}
