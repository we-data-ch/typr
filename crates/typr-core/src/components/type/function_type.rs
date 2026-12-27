#![allow(dead_code, unused_variables, unused_imports, unreachable_code, unused_assignments)]
use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::language::Lang;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::Type;
use crate::components::r#type::VecType;
use crate::processes::type_checking::function_application::function_arguments_accept;
use crate::processes::type_checking::lifting::{lift_call, Lifting};
use crate::processes::type_checking::unification_map::UnificationMap;
use crate::utils::builder;

#[derive(Debug, Clone, PartialEq)]
pub struct FunctionType {
    arguments: Vec<Type>,
    return_type: Type,
    infered_return_type: Type,
    help_data: HelpData,
    vec_type: VecType,
    is_variadic: bool,
    // Number of leading parameters with no default value. Parameters from
    // this index onward (up to `arguments.len()`) all have a default and
    // may be omitted by the caller.
    min_arity: usize,
}

/// A lifted call the arguments fit, with the generics one step binds.
struct LiftedMatch {
    lifting: Lifting,
    bindings: UnificationMap,
}

//main
impl FunctionType {
    pub fn new(vec_type: VecType, arguments: Vec<ArgumentType>, return_type: Type, help_data: HelpData) -> Self {
        let is_variadic = arguments.last().map(|a| a.is_variadic()).unwrap_or(false);
        let min_arity = arguments.iter().take_while(|a| !a.has_default()).count();
        let arguments: Vec<Type> = arguments.iter().map(|arg| arg.get_type()).collect();
        Self {
            return_type,
            help_data,
            arguments,
            vec_type,
            infered_return_type: builder::empty_type(),
            is_variadic,
            min_arity,
        }
    }

    pub fn adjust_nb_parameters(self, nb: usize) -> Self {
        let arguments = if self.is_variadic {
            let fixed_count = self.arguments.len().saturating_sub(1);
            if nb >= fixed_count {
                let variadic_type = self.arguments.last().cloned().unwrap_or(builder::any_type());
                let mut expanded = self.arguments[..fixed_count].to_vec();
                for _ in fixed_count..nb {
                    expanded.push(variadic_type.clone());
                }
                expanded
            } else {
                (0..nb).map(|_| builder::any_type()).collect()
            }
        } else if self.arguments.len() == nb {
            self.arguments
        } else {
            (0..nb).map(|_| builder::any_type()).collect::<Vec<Type>>()
        };

        Self { arguments, ..self }
    }

    pub fn is_variadic(&self) -> bool {
        self.is_variadic
    }

    pub fn min_arity(&self) -> usize {
        self.min_arity
    }

    pub fn has_defaults(&self) -> bool {
        self.min_arity < self.arguments.len()
    }

    pub fn set_vectorized(self, vec_type: VecType) -> Self {
        Self { vec_type, ..self }
    }

    pub fn is_vectorized(&self) -> bool {
        !self.vec_type.is_empty()
    }

    pub fn get_vec_type(&self) -> VecType {
        self.vec_type.clone()
    }

    fn unification(context: &Context, types: &[Type], param_types: &[Type]) -> Option<UnificationMap> {
        function_arguments_accept(types, param_types, context)
            .then(|| context.get_unification_map(types, param_types))
            .flatten()
    }

    fn lift_and_unification(context: &Context, types: &[Type], param_types: &[Type]) -> Option<LiftedMatch> {
        let lifting = lift_call(context, types, param_types).ok()?;
        let bindings = context.get_unification_map(&lifting.step_types(), param_types)?;
        Some(LiftedMatch { lifting, bindings })
    }

    /// The signature a lifted call sees: mapped parameters and the result gain
    /// one level, held parameters keep their type.
    fn apply_lifting(self, context: &Context, matched: LiftedMatch) -> FunctionType {
        let LiftedMatch { lifting, bindings } = matched;
        let widen = |typ: &Type| {
            let length = builder::integer_type(lifting.length);
            Type::vec(lifting.kind.clone(), length, typ.clone(), typ.get_help_data())
        };
        let arguments = self
            .arguments
            .iter()
            .zip(&lifting.arguments)
            .map(|(param, arg)| if arg.mapped { widen(param) } else { param.clone() })
            .collect();
        let return_type = widen(&self.return_type);
        Self {
            arguments,
            return_type,
            vec_type: lifting.kind.clone(),
            ..self
        }
        .apply_unification_to_return_type(context, bindings)
    }

    fn match_direct_or_lifted(self, types: &[Type], context: &Context) -> Option<Self> {
        let param_types = self.get_param_types();
        match Self::unification(context, types, &param_types) {
            Some(um) => Some(self.apply_unification_to_return_type(context, um)),
            None => Self::lift_and_unification(context, types, &param_types)
                .map(|matched| self.apply_lifting(context, matched)),
        }
    }

    /// The parameters a call with `count` arguments fills: the variadic one is
    /// repeated, trailing defaults may be left out. `None` for a wrong arity.
    pub fn params_for_call(&self, count: usize) -> Option<Vec<Type>> {
        if self.is_variadic {
            let fixed = self.arguments.len().saturating_sub(1);
            let variadic = self.arguments.last()?;
            return (count >= fixed).then(|| {
                let mut params = self.arguments[..fixed].to_vec();
                params.resize(count, variadic.clone());
                params
            });
        }
        (self.min_arity..=self.arguments.len())
            .contains(&count)
            .then(|| self.arguments[..count].to_vec())
    }

    pub fn infer_return_type(self, types: &[Type], context: &Context) -> Option<Self> {
        if self.is_variadic {
            let params = self.params_for_call(types.len())?;
            return self.set_params(params).match_direct_or_lifted(types, context);
        }
        self.match_direct_or_lifted(types, context)
    }

    pub fn infer_return_type_direct(self, types: &[Type], context: &Context) -> Option<Self> {
        let param_types = self.get_param_types();
        // Exact-arity match only: arity-flexible calls go through the
        // variadic path or `infer_return_type_partial` instead. Without this
        // guard, `Context::get_unification_map`'s `zip` silently ignores a
        // shorter `types` against the trailing, unmatched params.
        if types.len() != param_types.len() {
            return None;
        }
        Self::unification(context, types, &param_types).map(|um| self.apply_unification_to_return_type(context, um))
    }

    pub fn infer_return_type_vectorized(self, types: &[Type], context: &Context) -> Option<Self> {
        let param_types = self.get_param_types();
        if types.len() != param_types.len() {
            return None;
        }
        Self::lift_and_unification(context, types, &param_types).map(|matched| self.apply_lifting(context, matched))
    }

    /// Matches a call with fewer arguments than declared, when the missing
    /// trailing parameters all have a default value (`has_defaults()`).
    /// Unifies only against the supplied `types`, truncating the signature
    /// to that length — the omitted defaulted params never participate in
    /// unification. The transpiled R function carries its own native
    /// default syntax, so the caller-supplied argument count is all that
    /// needs to round-trip through here.
    pub fn infer_return_type_partial(self, types: &[Type], context: &Context) -> Option<Self> {
        if !self.has_defaults() || self.is_variadic || types.len() >= self.arguments.len() {
            return None;
        }
        let params = self.params_for_call(types.len())?;
        self.set_params(params).match_direct_or_lifted(types, context)
    }

    fn apply_unification_to_return_type(self, context: &Context, um: UnificationMap) -> FunctionType {
        let new_return_type = um.apply_unification_type(context, &self.get_return_type()).0;
        let new_args: Vec<Type> = self
            .get_param_types()
            .iter()
            .map(|arg| um.apply_unification_type(context, arg).0)
            .collect();
        self.set_infered_return_type(new_return_type.clone())
            .set_params(new_args)
            .set_return_type(new_return_type)
    }

    pub fn set_infered_return_type(self, ret_typ: Type) -> Self {
        Self {
            infered_return_type: ret_typ,
            ..self
        }
    }

    pub fn get_param_types(&self) -> Vec<Type> {
        self.arguments.clone()
    }

    pub fn get_return_type(&self) -> Type {
        self.return_type.clone()
    }

    pub fn get_infered_return_type(&self) -> Type {
        self.infered_return_type.clone()
    }

    pub fn get_help_data(&self) -> HelpData {
        self.help_data.clone()
    }

    /// RFC 0028: an untyped R function's signature is exactly n `Any`
    /// parameters (n possibly 0), non-variadic, returning `Any` — the shape
    /// `Lang::RFunction`'s typing rule now produces. Used to pick the
    /// arity-specific error message over the generic no-matching-signature
    /// one when a call's argument count doesn't match.
    pub fn is_r_function(&self) -> bool {
        !self.is_variadic
            && self.return_type == builder::any_type()
            && self.arguments.iter().all(|t| *t == builder::any_type())
    }

    pub fn get_first_param(&self) -> Option<Type> {
        let params = self.get_param_types();
        if !params.is_empty() {
            Some(params[0].clone())
        } else {
            None
        }
    }

    pub fn set_help_data(self, h: HelpData) -> Self {
        Self { help_data: h, ..self }
    }

    pub fn set_params(self, params: Vec<Type>) -> Self {
        Self {
            arguments: params,
            ..self
        }
    }

    pub fn set_return_type(self, ret_typ: Type) -> Self {
        Self {
            return_type: ret_typ,
            ..self
        }
    }
}

impl TryFrom<Type> for FunctionType {
    type Error = String;

    fn try_from(value: Type) -> Result<Self, Self::Error> {
        match value {
            Type::Function(args, ret, h) => Ok(FunctionType::new(VecType::Empty, args, *ret, h)),
            // RFC 0028: same variadic-Any shape as `Type::to_function_type()`.
            Type::UnknownFunction(h) => Ok(FunctionType::new(
                VecType::Empty,
                vec![ArgumentType::new("...", &builder::any_type()).set_variadic(true)],
                builder::any_type(),
                h.clone(),
            )),
            _ => Err(format!("{} is a type not convertible to FunctionType", value)),
        }
    }
}

impl Default for FunctionType {
    fn default() -> FunctionType {
        FunctionType {
            arguments: vec![],
            return_type: builder::unknown_function_type(),
            infered_return_type: builder::empty_type(),
            help_data: HelpData::default(),
            vec_type: VecType::Empty,
            is_variadic: false,
            min_arity: 0,
        }
    }
}
