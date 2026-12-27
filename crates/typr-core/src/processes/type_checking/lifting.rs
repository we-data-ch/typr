//! Which arguments of a lifted call are mapped, and which are held.
//!
//! The checker (`FunctionType`) and the transpiler both read the answer here:
//! the R emitted for a lifted call has to iterate over the arguments the
//! checker counted. See `rfcs/0000-lift-array-parameters.md`.

use crate::components::context::Context;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::type_checking::function_application::function_arguments_accept;
use crate::processes::type_checking::match_types_to_generic;
use crate::processes::type_checking::overload_overlap::most_specific_first;
use crate::utils::standard_library::validate_vectorization;
use std::collections::HashSet;

/// One argument of a lifted call.
#[derive(Debug, Clone, PartialEq)]
pub struct LiftedArgument {
    /// One element per step; otherwise the argument is passed whole at each.
    pub mapped: bool,
    /// The parameter is itself an array: a mapped argument gives it a row.
    pub array_parameter: bool,
    /// What one step receives.
    pub step_type: Type,
}

/// A call that can be lifted: at least one argument is mapped.
#[derive(Debug, Clone, PartialEq)]
pub struct Lifting {
    pub arguments: Vec<LiftedArgument>,
    pub kind: VecType,
    /// Number of steps, 0 when it is not known.
    pub length: i32,
}

impl Lifting {
    pub fn mapped_positions(&self) -> Vec<usize> {
        self.arguments
            .iter()
            .enumerate()
            .filter(|(_, arg)| arg.mapped)
            .map(|(i, _)| i)
            .collect()
    }

    pub fn step_types(&self) -> Vec<Type> {
        self.arguments.iter().map(|arg| arg.step_type.clone()).collect()
    }

    /// Does a step receive a row? Such a call never runs once on the whole array.
    pub fn maps_rows(&self) -> bool {
        self.arguments.iter().any(|arg| arg.mapped && arg.array_parameter)
    }
}

/// Why a call cannot be lifted.
#[derive(Debug, Clone, PartialEq)]
pub enum LiftFailure {
    /// Neither this argument nor its elements fit the parameter.
    Argument(usize),
    /// These two mapped arguments have different known lengths.
    Lengths(usize, usize),
    /// Nothing to map, or arguments that cannot be lifted together.
    NotLiftable,
}

/// A non-opaque alias hiding an array (`type Numbers <- [int]`) lifts like the
/// array itself; an opaque one reduces to itself and stays a single value.
fn expose_array(context: &Context, typ: &Type) -> Type {
    match typ {
        Type::Alias(..) => match typ.reduce(context) {
            reduced @ Type::Vec(..) => reduced,
            _ => typ.clone(),
        },
        _ => typ.clone(),
    }
}

fn is_array_parameter(context: &Context, param: &Type) -> bool {
    match param.reduce(context) {
        Type::Vec(..) => true,
        Type::Refined(base, ..) => matches!(*base, Type::Vec(..)),
        _ => false,
    }
}

/// Holding comes first for an array parameter, mapping first for any other:
/// `T` and `Any` accept an array whole, but take its elements in a lifted call.
fn classify_argument(context: &Context, typ: &Type, param: &Type) -> Option<LiftedArgument> {
    let array_parameter = is_array_parameter(context, param);
    let fits = |typ: &Type| match_types_to_generic(context, typ, param).is_some();
    let held = || {
        fits(typ).then(|| LiftedArgument {
            mapped: false,
            array_parameter,
            step_type: typ.clone(),
        })
    };
    let mapped = || match typ {
        // A data frame is a table, not a vector of rows: it is never lifted.
        Type::Vec(VecType::DataFrame, ..) => None,
        Type::Vec(_, _, elem, _) if fits(elem) => Some(LiftedArgument {
            mapped: true,
            array_parameter,
            step_type: (**elem).clone(),
        }),
        _ => None,
    };
    if array_parameter {
        held().or_else(mapped)
    } else {
        mapped().or_else(held)
    }
}

/// Is a type variable of `held` also the one of a mapped argument? In
/// `extend: ([#N, T], T)`, `T` is an element of the first argument: with
/// `extend([1, 2, 3], [4])`, `[4]` is a wrong element, not a call to lift.
/// Such a call is lifted only when both arrays have the same length.
fn shares_type_variable(held: &Type, params: &[Type], arguments: &[LiftedArgument]) -> bool {
    let names = |typ: &Type| -> HashSet<String> {
        typ.extract_generics()
            .into_iter()
            .filter_map(|generic| match generic {
                Type::Generic(name, _) => Some(name),
                _ => None,
            })
            .collect()
    };
    let held = names(held);
    params
        .iter()
        .zip(arguments)
        .any(|(param, arg)| arg.mapped && !held.is_disjoint(&names(param)))
}

/// Lifts a call over one level of its arguments, `params` having one entry per
/// argument.
pub fn lift_call(context: &Context, types: &[Type], params: &[Type]) -> Result<Lifting, LiftFailure> {
    let types: Vec<Type> = types.iter().map(|typ| expose_array(context, typ)).collect();
    let arguments = types
        .iter()
        .zip(params)
        .enumerate()
        .map(|(i, (typ, param))| classify_argument(context, typ, param).ok_or(LiftFailure::Argument(i)))
        .collect::<Result<Vec<_>, _>>()?;
    // Only the mapped arguments decide the number of steps.
    let sizes: Vec<(usize, (i32, VecType, Type))> = types
        .iter()
        .zip(&arguments)
        .enumerate()
        .filter(|(_, (_, arg))| arg.mapped)
        .map(|(i, (typ, _))| (i, typ.get_size_type()))
        .collect();
    let known: Vec<(usize, i32)> = sizes
        .iter()
        .map(|(i, (size, _, _))| (*i, *size))
        .filter(|(_, size)| *size > 1)
        .collect();
    if let Some((first, other)) = known.first().and_then(|first| {
        known
            .iter()
            .find(|(_, size)| *size != first.1)
            .map(|other| (first, other))
    }) {
        return Err(LiftFailure::Lengths(first.0, other.0));
    }
    let (length, kind, _) = validate_vectorization(sizes.into_iter().map(|(_, size)| size).collect::<HashSet<_>>())
        .and_then(|sizes| sizes.into_iter().max_by_key(|(size, _, _)| *size))
        .ok_or(LiftFailure::NotLiftable)?;
    if types.iter().zip(params).zip(&arguments).any(|((typ, param), arg)| {
        !arg.mapped
            && arg.array_parameter
            && typ.get_size_type().0 != length
            && shares_type_variable(param, params, &arguments)
    }) {
        return Err(LiftFailure::NotLiftable);
    }
    let lifting = Lifting {
        arguments,
        kind,
        length,
    };
    function_arguments_accept(&lifting.step_types(), params, context)
        .then_some(lifting)
        .ok_or(LiftFailure::NotLiftable)
}

/// The signature of `name` a lifted call resolves to, and how it is lifted.
pub fn lifted_signature(context: &Context, name: &str, types: &[Type]) -> Option<(FunctionType, Lifting)> {
    let signatures: Vec<FunctionType> = context
        .get_functions_from_name(name)
        .into_iter()
        .filter_map(|(_, typ)| FunctionType::try_from(typ).ok())
        .collect();
    most_specific_first(context, &signatures).into_iter().find_map(|sig| {
        let params = sig.params_for_call(types.len())?;
        lift_call(context, types, &params).ok().map(|lifting| (sig, lifting))
    })
}

/// The `help:` line of a call no signature accepts, when lifting it was tried
/// and one level was not enough, or the lengths differ.
pub fn failure_help(context: &Context, name: &str, types: &[Type]) -> Option<String> {
    context.get_functions_from_name(name).into_iter().find_map(|(_, typ)| {
        let Type::Function(declared, _, _) = &typ else {
            return None;
        };
        let params = FunctionType::try_from(typ.clone()).ok()?.params_for_call(types.len())?;
        let label = |i: usize| {
            declared
                .get(i)
                .or(declared.last())
                .map(|arg| arg.get_argument_str())
                .unwrap_or_default()
        };
        match lift_call(context, types, &params).err()? {
            LiftFailure::Argument(i) => match expose_array(context, &types[i]) {
                Type::Vec(kind, length, elem, _)
                    if kind != VecType::DataFrame
                        && (matches!(*elem, Type::Vec(..)) || !is_array_parameter(context, &params[i])) =>
                {
                    let steps = match length.as_known() {
                        Some(1) => "1 element".to_string(),
                        Some(n) => format!("{n} elements"),
                        None => "its elements".to_string(),
                    };
                    Some(format!(
                        "lifted over {steps}, '{}' would receive {}, but it expects {}",
                        label(i),
                        elem.pretty(),
                        params[i].pretty()
                    ))
                }
                _ => None,
            },
            LiftFailure::Lengths(i, j) => {
                let size = |i: usize| expose_array(context, &types[i]).get_size_type().0;
                Some(format!(
                    "'{}' has {} elements and '{}' has {}: arguments lifted together need the same length",
                    label(i),
                    size(i),
                    label(j),
                    size(j)
                ))
            }
            LiftFailure::NotLiftable => None,
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::utils::builder;

    fn int() -> Type {
        builder::integer_type_default()
    }

    fn array(length: i32, elem: Type) -> Type {
        builder::array_type(builder::integer_type(length), elem)
    }

    fn lift(types: &[Type], params: &[Type]) -> Result<Lifting, LiftFailure> {
        lift_call(&Context::default(), types, params)
    }

    #[test]
    fn rows_are_mapped_over_an_array_parameter() {
        let lifting = lift(&[array(3, array(2, int()))], &[array(2, int())]).unwrap();
        assert_eq!((lifting.length, lifting.mapped_positions()), (3, vec![0]));
        assert!(lifting.maps_rows());
    }

    #[test]
    fn a_held_argument_does_not_count_in_the_lengths() {
        let lifting = lift(&[array(3, int()), array(2, int())], &[int(), array(2, int())]).unwrap();
        assert_eq!((lifting.length, lifting.mapped_positions()), (3, vec![0]));
        assert!(!lifting.maps_rows());
    }

    #[test]
    fn mapped_lengths_must_agree() {
        let failure = lift(&[array(3, int()), array(2, array(2, int()))], &[int(), array(2, int())]);
        assert_eq!(failure, Err(LiftFailure::Lengths(0, 1)));
    }

    #[test]
    fn only_one_level_is_removed() {
        assert_eq!(
            lift(&[array(2, array(2, int()))], &[int()]),
            Err(LiftFailure::Argument(0))
        );
    }

    #[test]
    fn a_fixed_length_is_not_widened() {
        assert_eq!(
            lift(&[array(2, array(3, int()))], &[array(2, int())]),
            Err(LiftFailure::Argument(0))
        );
    }

    #[test]
    fn an_element_of_a_held_array_is_not_lifted() {
        // `extend: ([#N, T], T)` refuses `extend([1, 2, 3], [4])` (case 0196).
        let generic = builder::generic_type();
        let length = Type::IndexGen("N".to_string(), Default::default());
        let params = [builder::array_type(length, generic.clone()), generic];
        let failure = lift(&[array(3, int()), array(1, int())], &params);
        assert_eq!(failure, Err(LiftFailure::NotLiftable));
    }

    #[test]
    fn nothing_to_map_is_not_a_lift() {
        assert_eq!(lift(&[int()], &[int()]), Err(LiftFailure::NotLiftable));
    }
}
