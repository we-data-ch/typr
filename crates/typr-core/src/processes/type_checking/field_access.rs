//! Shared field/member-lookup helpers for the `Op::Dot`/`Op::Pipe` (see
//! `dot_pipe_access.rs`) and `Op::Dollar` (see `dollar_access.rs`) arms.
//!
//! Both arms repeat the same shape at every branch: find `name` in a field
//! set, and either return its type or push an error and fall back to `Any`.
//! These helpers factor out the lookup + error-push, leaving each call site
//! to decide what to do with the found `Type` (return it directly, unwrap a
//! `Vec` layer for a DataFrame column, etc).
use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::Lang;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::type_checking::flatten_operator_union;
use crate::utils::builder;
/// Whether `ty` contains at least one tag variant.
pub fn contains_tag(context: &Context, ty: &Type) -> bool {
    let reduced = ty.reduce(context);
    flatten_operator_union(&reduced)
        .iter()
        .any(|member| matches!(member, Type::Tag(_, _, _)))
}

/// Shared typing of `$value` / `.value` on tag receivers.
/// Returns `None` when the receiver is not tag-shaped, so ordinary record,
/// module, dataframe, and scalar field handling remains unchanged.
pub fn tag_value_type(
    context: &Context,
    receiver: &Type,
    name_help: HelpData,
    errors: &mut Vec<TypRError>,
) -> Option<Type> {
    let reduced = receiver.reduce(context);
    let members = flatten_operator_union(&reduced);
    let has_tag = members.iter().any(|member| matches!(member, Type::Tag(_, _, _)));
    if !has_tag {
        return None;
    }

    let mut bare_names = Vec::new();
    let mut non_tag_names = Vec::new();
    let mut payloads = Vec::new();

    for member in &members {
        match member {
            Type::Tag(name, payload, _) if matches!(payload.as_ref(), Type::Empty(_)) => {
                bare_names.push(name.clone());
            }
            Type::Tag(_, payload, _) => payloads.push((**payload).clone()),
            other => non_tag_names.push(other.clone()),
        }
    }

    if !bare_names.is_empty() || !non_tag_names.is_empty() {
        errors.push(TypRError::Type(TypeError::TagWithoutValue {
            bare_names,
            non_tag_names,
            union_type: reduced,
            help_data: name_help,
        }));
        return None;
    }

    payloads.sort_by(|a, b| a.pretty().cmp(&b.pretty()));
    payloads.dedup();
    Some(if payloads.len() == 1 {
        payloads.remove(0)
    } else {
        builder::union_type(&payloads)
    })
}

/// Looks up `name` in a record/module field set, regardless of the
/// underlying container (`HashSet<ArgumentType>`, `Vec<ArgumentType>`, ...).
pub fn find_field<'a, I>(fields: I, name: &str) -> Option<Type>
where
    I: IntoIterator<Item = &'a ArgumentType>,
{
    fields
        .into_iter()
        .find(|at| at.get_argument_str() == name)
        .map(|at| at.get_type())
}

/// `record.field` / `record$field` lookup: on miss, pushes `FieldNotFound`
/// against `receiver_type` (the type the field was looked up on).
pub fn find_field_or_push_error<'a, I>(
    fields: I,
    name: &str,
    receiver_type: &Type,
    help_data: HelpData,
    errors: &mut Vec<TypRError>,
) -> Option<Type>
where
    I: IntoIterator<Item = &'a ArgumentType>,
{
    match find_field(fields, name) {
        Some(ty) => Some(ty),
        None => {
            errors.push(TypRError::Type(TypeError::FieldNotFound(
                (name.to_string(), help_data),
                receiver_type.clone(),
            )));
            None
        }
    }
}

/// The type a dataframe's record body stores for a column: the element type
/// of the column vector (`[3, num]` -> `num`), as `df[3]{a: num}` writes it.
/// A non-vector type is kept as is (it was already reported where the
/// column was built).
pub fn column_element_type(column: &Type) -> Type {
    match column {
        Type::Vec(_, _, inner, _) => (**inner).clone(),
        other => other.clone(),
    }
}

/// `df$col` / `df.col` on a typed dataframe (`reduced_df` is its reduced
/// `Vec(DataFrame, N, Record{...})`): the column, as a plain vector of the
/// column's element type with the dataframe's row count. `None` (after
/// pushing an error) when the column is unknown or the body isn't a record.
pub fn dataframe_column_or_push_error(
    reduced_df: &Type,
    receiver_type: &Type,
    name: &str,
    name_help: HelpData,
    expr_help: HelpData,
    errors: &mut Vec<TypRError>,
) -> Option<Type> {
    let (body, h) = match reduced_df {
        Type::Vec(VecType::DataFrame, _, body, h) => (body, h),
        _ => return None,
    };
    let fields = match body.as_ref() {
        Type::Record(fields, _) => fields,
        _ => {
            errors.push(TypRError::Type(TypeError::WrongExpression(expr_help)));
            return None;
        }
    };
    let inner_type = column_element_type(&find_field_or_push_error(
        fields,
        name,
        receiver_type,
        name_help,
        errors,
    )?);
    Some(Type::vec(
        VecType::Vector,
        reduced_df.vec_length().unwrap_or_else(builder::any_type),
        inner_type,
        h.clone(),
    ))
}

/// `module.member` / `module$member` lookup: on miss, pushes
/// `UndefinedVariable` (modules track missing members that way, unlike
/// records/DataFrames).
pub fn find_module_field_or_push_error<'a, I>(
    fields: I,
    name: &str,
    help_data: HelpData,
    errors: &mut Vec<TypRError>,
) -> Option<Type>
where
    I: IntoIterator<Item = &'a ArgumentType>,
{
    match find_field(fields, name) {
        Some(ty) => Some(ty),
        None => {
            errors.push(TypRError::Type(TypeError::UndefinedVariable(Lang::Variable {
                name: name.to_string(),
                is_opaque: false,
                related_type: builder::any_type(),
                help_data,
            })));
            None
        }
    }
}

/// `ty` as shown in a "not a record" diagnostic: the alias name followed by
/// what it stands for (`Position (= Vec[2, int])`), so the user sees why
/// the field/spread is rejected without looking up the alias.
pub fn display_with_reduction(context: &Context, ty: &Type) -> String {
    let (shown, reduced) = (ty.pretty(), ty.reduce(context).pretty());
    if shown == reduced {
        shown
    } else {
        format!("{} (= {})", shown, reduced)
    }
}
