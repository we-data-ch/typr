//! `Op::Dot` (`e1.e2`) and `Op::Pipe` (`e1 |> e2`): both share the same
//! "receiver-first" desugaring and field-access rules, so they're typed by
//! the same function.
use crate::components::context::Context;
use crate::components::error_message::type_error::{Explained, TypeError};
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::operators::Op;
use crate::components::language::Lang;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::type_checking::field_access;
use crate::processes::type_checking::type_context::TypeContext;
use crate::processes::type_checking::typing;
use crate::utils::builder;

/// `.` calls a function and `$` reads a field: `p.name` is refused in favour of
/// `p$name`. The access is still typed, so the rest of the program is checked.
fn dot_field_read(expr: &Lang, field: &str) -> Vec<TypRError> {
    let Lang::Operator {
        operator: Op::Dot(_),
        lhs,
        ..
    } = expr
    else {
        return Vec::new();
    };
    let field = field.trim();
    vec![TypRError::Type(TypeError::DotFieldRead(Explained::new(
        format!("`.{field}` does not read a field: `.` calls a function"),
        "This is a field",
        format!("Read it with `$`: `...${field}`."),
        &lhs.get_help_data(),
    )))]
}

pub fn dot_pipe_access(context: &Context, expr: &Lang, e1: &Lang, e2: &Lang) -> TypeContext {
    // Uniform function call over the native `c(...)` vector constructor:
    // `receiver.c(args)` desugars to `c(receiver, args)` (a Lang::Vector,
    // not a FunctionApp), so handle it before the generic method case.
    if let Lang::Vector { value: v, help_data: h } = e2.clone() {
        let new_vec = Lang::Vector {
            value: [e1.clone()].iter().chain(v.iter()).cloned().collect(),
            help_data: h.clone(),
        };
        return typing(context, &new_vec);
    }

    // Method-call sugar: `receiver.method(args)` / `receiver |> method(args)`
    // desugars to `method(receiver, args)` regardless of `receiver`'s type.
    if let Lang::FunctionApp {
        identifier: exp,
        arguments: v,
        help_data: h,
    } = e2.clone()
    {
        let fun_app = Lang::FunctionApp {
            identifier: exp,
            arguments: [e1.clone()].iter().chain(v.iter()).cloned().collect(),
            help_data: h.clone(),
        };
        return typing(context, &fun_app);
    }

    // Plain field access (`receiver.field`, e.g. `self.objects`, `p.x`):
    // built by the generic operator `combine()` with `e1` = receiver and
    // `e2` = the bare field-name token. This must be tried before the
    // generic `(ty2, e1)` matching below, which instead assumes `e2` is
    // the receiver (`e1` the index/name) — the convention used by the
    // *synthetic* tuple-destructuring node built in `parsing/mod.rs`
    // (`rhs: Integer(index), lhs: tmp_var`). Typing a bare field-name
    // token as a free variable can never legitimately produce a
    // `Type::Record`, so without this, `receiver.field` could only ever
    // fall through to the catch-all `WrongExpression` error below.
    if let Lang::Variable { name, .. } | Lang::Char { value: name, .. } = e2 {
        let ty1 = e1.typing(context).value.reduce(context);
        if name == "value" {
            let mut errors = Vec::new();
            if let Some(ty) = field_access::tag_value_type(context, &ty1, e2.get_help_data(), &mut errors) {
                return TypeContext::new(ty, expr.clone(), context.clone()).with_errors(errors);
            }
            if field_access::contains_tag(context, &ty1) {
                return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors);
            }
        }
        // `df.col`: a typed dataframe's column, exactly like `df$col`.
        if let Type::Vec(VecType::DataFrame, _, _, _) = ty1 {
            let mut errors = dot_field_read(expr, name);
            return field_access::dataframe_column_or_push_error(
                &ty1,
                &ty1,
                name,
                e2.get_help_data(),
                expr.get_help_data(),
                &mut errors,
            )
            .map(|ty| TypeContext::new(ty, expr.clone(), context.clone()).with_errors(errors.clone()))
            .unwrap_or_else(|| {
                TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors.clone())
            });
        }
        if let Type::Record(fields, _) = ty1.clone() {
            let mut errors = dot_field_read(expr, name);
            return field_access::find_field_or_push_error(&fields, name, &ty1, e2.get_help_data(), &mut errors)
                .map(|ty| TypeContext::new(ty, expr.clone(), context.clone()).with_errors(errors.clone()))
                .unwrap_or_else(|| {
                    TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors.clone())
                });
        }
    }

    let tc2 = typing(context, e2);
    let mut errors = tc2.errors;
    let ty2 = tc2.value.reduce(context);

    match (ty2.clone(), e1.clone()) {
        (Type::Record(fields, _), Lang::Variable { name, help_data: h, .. }) => {
            field_access::find_field_or_push_error(&fields, &name, &ty2, h, &mut errors)
                .map(|ty| TypeContext::new(ty, expr.clone(), context.clone()).with_errors(errors.clone()))
                .unwrap_or_else(|| {
                    TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors.clone())
                })
        }
        (
            Type::Record(fields, _),
            Lang::Char {
                value: name,
                help_data: h,
            },
        ) => field_access::find_field_or_push_error(&fields, &name, &ty2, h, &mut errors)
            .map(|ty| TypeContext::new(ty, expr.clone(), context.clone()).with_errors(errors.clone()))
            .unwrap_or_else(|| {
                TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors.clone())
            }),
        (Type::Tuple(vals, _), Lang::Integer { value: i, help_data: h }) => match vals.get((i - 1) as usize) {
            Some(typ) => TypeContext::new(typ.clone(), expr.clone(), context.clone()).with_errors(errors),
            None => {
                errors.push(TypRError::Type(TypeError::WrongExpression(h)));
                TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
            }
        },
        (_, _) => {
            errors.push(TypRError::Type(TypeError::WrongExpression(expr.get_help_data())));
            TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
        }
    }
}
