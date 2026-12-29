#![allow(dead_code, unused_variables, unused_imports, unreachable_code, unused_assignments)]
pub mod constructor_call;
pub mod dollar_access;
pub mod dot_pipe_access;
pub mod embedding;
pub mod facets;
pub mod field_access;
pub mod function;
pub mod function_application;
pub mod interface_satisfaction;
pub mod let_expression;
pub mod lifting;
pub mod match_expression;
pub mod module_cache;
pub mod narrowing;
pub mod overload_overlap;
pub mod partial_application;
pub mod refinement_check;
pub mod signature_expression;
pub mod signature_normalization;
pub mod state_lift;
pub mod type_arithmetic;
pub mod type_checker;
pub mod type_comparison;
pub mod type_context;
pub mod type_recorder;
pub mod unification;
pub mod unification_map;
pub mod vectorizability;

use crate::components::context::config::Target;
use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::{Explained, TypeError};
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::argument_value::ArgumentValue;
use crate::components::language::array_lang::ArrayLang;
use crate::components::language::operators::symbolic_operator_of;
use crate::components::language::operators::Op;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::language::ModulePosition;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::is_rigid_name;
use crate::components::r#type::kind::Kind;
use crate::components::r#type::tint::Tint;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::ConstructorCategory;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::type_checking::constructor_call::constructor_call;
use crate::processes::type_checking::dollar_access::dollar_access;
use crate::processes::type_checking::dot_pipe_access::dot_pipe_access;
use crate::processes::type_checking::function::check_return;
use crate::processes::type_checking::function::function;
use crate::processes::type_checking::function_application::function_application;
use crate::processes::type_checking::let_expression::let_expression;
use crate::processes::type_checking::match_expression::match_expression;
use crate::processes::type_checking::refinement_check::{coerce_to, field_obligations, with_obligations, Coercion};

use crate::processes::type_checking::partial_application::partial_application;
use crate::processes::type_checking::signature_expression::signature_expression;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::type_context::TypeContext;
use crate::utils::builder;
use std::collections::HashSet;
use std::error::Error;

#[cfg(not(target_arch = "wasm32"))]
use std::process::Command;

/// Result of type checking, containing the type context and collected errors
#[derive(Debug, Clone)]
pub struct TypingResult {
    /// The type context with the inferred type, transformed Lang, and updated context
    pub type_context: TypeContext,
    /// All type errors collected during type checking
    pub errors: Vec<TypRError>,
}

impl TypingResult {
    /// Create a new TypingResult from a TypeContext
    pub fn new(tc: TypeContext) -> Self {
        let errors = tc.errors.clone();
        TypingResult {
            type_context: tc,
            errors,
        }
    }

    /// Check if type checking produced any errors
    pub fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }

    /// Get the inferred type
    pub fn get_type(&self) -> &Type {
        &self.type_context.value
    }

    /// Get the transformed Lang expression
    pub fn get_lang(&self) -> &Lang {
        &self.type_context.lang
    }

    /// Get the updated context
    pub fn get_context(&self) -> &Context {
        &self.type_context.context
    }

    /// Get all errors
    pub fn get_errors(&self) -> &Vec<TypRError> {
        &self.errors
    }

    /// Display all errors as formatted strings
    pub fn display_errors(&self) -> Vec<String> {
        self.errors.iter().map(|e| e.clone().display()).collect()
    }
}

impl From<TypeContext> for TypingResult {
    fn from(tc: TypeContext) -> Self {
        TypingResult::new(tc)
    }
}

/// Perform type checking and return a TypingResult with all collected errors
///
/// This function performs type checking on the given expression and collects
/// all type errors instead of panicking. The caller can then handle the errors
/// appropriately (e.g., display all errors, continue with partial results).
///
/// # Arguments
/// * `context` - The typing context with known variables and types
/// * `expr` - The expression to type check
///
/// # Returns
/// A `TypingResult` containing the inferred type (or `Any` if errors occurred)
/// and all collected type errors.
pub fn typing_with_errors(context: &Context, expr: &Lang) -> TypingResult {
    let tc = typing(context, expr);
    TypingResult::new(tc)
}

/// Execute an R function and return the output.
/// Only available in native mode (not in WASM).
#[cfg(not(target_arch = "wasm32"))]
pub fn execute_r_function(function_code: &str) -> Result<String, Box<dyn Error>> {
    let r_script = format!("{}\n", function_code);

    let output = Command::new("Rscript").arg("-e").arg(&r_script).output()?;

    if output.status.success() {
        let stdout = String::from_utf8(output.stdout)?;
        Ok(stdout.trim().to_string())
    } else {
        let stderr = String::from_utf8(output.stderr)?;
        Err(format!("Erreur lors de l'exécution de R: {}", stderr).into())
    }
}

/// Stub for WASM mode - R execution is not supported
#[cfg(target_arch = "wasm32")]
pub fn execute_r_function(_function_code: &str) -> Result<String, Box<dyn Error>> {
    Err("R execution is not supported in WASM mode".into())
}

/// Validate that every `Name[N]{...}` record-constructor usage in `typ` refers to a
/// constructor declared (via `typeconstructor`) with the `Record` category.
fn validate_named_constructors(context: &Context, typ: &Type) -> Vec<TypRError> {
    typ.collect_named_constructors()
        .into_iter()
        .filter(|(name, _)| {
            !matches!(
                context.get_type_constructor(name),
                Some((_, _, ConstructorCategory::Record))
            )
        })
        .map(|(name, hd)| TypRError::Type(TypeError::UnknownTypeConstructor(name, hd)))
        .collect()
}

/// Types a declaration or statement. Like `typing_impl`, every arm is a single
/// call so that this frame, crossed by every nested `let`, stays small in a
/// debug build (see the comment on `typing_impl`).
pub fn eval(context: &Context, expr: &Lang) -> TypeContext {
    match expr {
        Lang::Let {
            variable: name,
            r#type: ty,
            expression: exp,
            is_public,
            is_testable,
            is_export,
            help_data: h,
        } => let_expression(context, name, ty, exp, *is_public, *is_testable, *is_export, h),
        Lang::Alias { .. } => eval_alias(context, expr),
        Lang::Assign { .. } => eval_assign(context, expr),
        // Type-checking never installs anything: packages are declared and installed
        // explicitly (`typr use`, `uvr add`). The package types come from the context.
        Lang::Library { .. } => eval_unknown_function(context, expr),
        Lang::Signature {
            identifier: var,
            target_type: typ,
            externs,
            ..
        } => signature_expression(context, expr, var, typ, externs.get(&Target::R).cloned()),
        Lang::Attribute { .. } => eval_unknown_function(context, expr),
        Lang::TypeConstructor { .. } => eval_type_constructor(context, expr),
        Lang::TestBlock { .. } => eval_test_block(context, expr),
        Lang::Module { .. } => eval_module(context, expr),
        Lang::ImportFrom { .. } => eval_import_from(context, expr),
        // `eval()` types *declarations/statements* (see the module doc comment
        // in CLAUDE.md); every other `Lang` variant is an expression that
        // `typing()` dispatches directly and never forwards here — every one
        // of its arms above that delegates to `eval()` matches on one exact
        // variant name (`Lang::Let { .. } => eval(...)`, etc.), so this arm is
        // provably unreachable today. It is still listed explicitly, rather
        // than folded into a wildcard, so that adding a new `Lang` variant
        // forces a compile error here — the developer then has to decide
        // whether it belongs in this list or needs real `eval()` logic,
        // instead of it silently falling back to `unknown_function_type()`
        // if some future caller ever does pass it in (see
        // audit_type_checking.md S3).
        Lang::Number { .. }
        | Lang::Integer { .. }
        | Lang::Bool { .. }
        | Lang::Char { .. }
        | Lang::Scope { .. }
        | Lang::Function { .. }
        | Lang::Lambda { .. }
        | Lang::Variable { .. }
        | Lang::FunctionApp { .. }
        | Lang::VecFunctionApp { .. }
        | Lang::ArrayIndexing { .. }
        | Lang::Array { .. }
        | Lang::List { .. }
        | Lang::DataFrame { .. }
        | Lang::Tuple { .. }
        | Lang::Lines { .. }
        | Lang::Comment { .. }
        | Lang::ModuleImport { .. }
        | Lang::Import { .. }
        | Lang::Test { .. }
        | Lang::Return { .. }
        | Lang::VecBlock { .. }
        | Lang::RBlock { .. }
        | Lang::Exp { .. }
        | Lang::Vector { .. }
        | Lang::Not { .. }
        | Lang::Use { .. }
        | Lang::StateLift { .. }
        | Lang::WhileLoop { .. }
        | Lang::Loop { .. }
        | Lang::Sequence { .. }
        | Lang::Tag { .. }
        | Lang::GenFunc { .. }
        | Lang::If { .. }
        | Lang::Match { .. }
        | Lang::ForLoop { .. }
        | Lang::RFunction { .. }
        | Lang::ExternBlock { .. }
        | Lang::KeyValue { .. }
        | Lang::Operator { .. }
        | Lang::TypePattern { .. }
        | Lang::Union(_, _, _)
        | Lang::JSBlock(_, _, _)
        | Lang::Break(_)
        | Lang::Next(_)
        | Lang::Null(_)
        | Lang::NA(_)
        | Lang::Empty(_)
        | Lang::Dots(_)
        | Lang::UseModule { .. }
        | Lang::ConstructorCall { .. }
        | Lang::ArrayConstructorCall { .. }
        | Lang::ValidatingCast { .. }
        | Lang::UnionConstructor { .. }
        | Lang::PartialApp { .. } => eval_unknown_function(context, expr),
    }
}

/// RFC parametrized interfaces: a parameter no method mentions could never be
/// checked nor inferred, and a method generic found only in a return type has
/// nothing to be chosen from.
fn validate_interface_generics(
    interface: &str,
    params: &HashSet<String>,
    methods: &std::collections::HashSet<ArgumentType>,
    h: &HelpData,
) -> Vec<TypRError> {
    let generics_of = |typ: &Type| {
        let mut names = HashSet::new();
        signature_normalization::visit(typ, &mut |t| {
            if let Type::Generic(name, _) = t {
                names.insert(name.clone());
            }
        });
        names
    };
    let mut used = HashSet::new();
    let mut errors = Vec::new();
    let mut methods: Vec<&ArgumentType> = methods.iter().collect();
    methods.sort_by_key(|m| m.get_argument_str());
    for method in methods {
        used.extend(generics_of(&method.get_type()));
        let Type::Function(args, ret, _) = method.get_type() else {
            continue;
        };
        let taken: HashSet<String> = args.iter().flat_map(|a| generics_of(&a.get_type())).collect();
        let mut only_returned: Vec<String> = generics_of(&ret)
            .into_iter()
            .filter(|g| g != "Self" && !params.contains(g) && !taken.contains(g))
            .collect();
        only_returned.sort();
        errors.extend(only_returned.into_iter().map(|g| {
            TypRError::Type(TypeError::InterfaceDeclaration(Explained::new(
                format!(
                    "Generic `{g}` of method `{}` only appears in its return type",
                    method.get_argument_str()
                ),
                "A call has nothing to choose it from",
                format!("Take a `{g}` as argument, or list it: `type {interface}<{g}> <- interface ...`."),
                h,
            )))
        }));
    }
    let mut unused: Vec<&String> = params.iter().filter(|p| !used.contains(*p)).collect();
    unused.sort();
    errors.extend(unused.into_iter().map(|p| {
        TypRError::Type(TypeError::InterfaceDeclaration(Explained::new(
            format!("Parameter `{p}` of interface `{interface}` is not used by any method"),
            "It could never be checked nor inferred",
            "Remove it, or use it in the signature of a method.",
            h,
        )))
    }));
    errors
}

#[inline(never)]
fn eval_alias(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Alias {
        identifier: exp,
        parameters: params,
        target_type: typ,
        help_data: h,
        ..
    } = expr
    else {
        unreachable!("eval_alias: called on a non-matching expression")
    };
    let var = match Var::try_from(exp) {
        Ok(v) => v.set_type(Type::Params(params.to_vec(), h.clone())),
        Err(_) => return TypeContext::new(builder::unknown_function_type(), expr.clone(), context.clone()),
    };
    // Inside a module body, opaque aliases are transparent so internal
    // functions can use operators on the underlying type.
    let effective_var = if context.is_in_module_body() && var.get_opacity() {
        var.clone().set_opacity(false)
    } else {
        var.clone()
    };
    let alias_context = context.clone().push_alias(effective_var.get_name(), typ.to_owned());
    let new_context = context
        .clone()
        .push_var_type(effective_var.clone(), typ.clone(), &alias_context);

    let mut errors = Vec::new();
    let generics_in_type = typ.extract_generics();
    let params_set: HashSet<String> = params
        .iter()
        .filter_map(|p| {
            if let Type::Generic(name, _) = p {
                Some(name.clone())
            } else {
                None
            }
        })
        .collect();
    let mut missing_generics: Vec<String> = Vec::new();

    for generic in &generics_in_type {
        if let Type::Generic(name, _) = generic {
            if !params_set.contains(name) {
                missing_generics.push(name.clone());
            }
        }
    }

    if !missing_generics.is_empty() {
        errors.push(TypRError::Type(TypeError::AliasMissingGenerics(
            var.get_name().to_string(),
            missing_generics,
            typ.clone(),
        )));
    }

    if let Type::Interface(methods, _) = typ {
        errors.extend(validate_interface_generics(&var.get_name(), &params_set, methods, h));
    }

    // An alias-to-alias target that isn't in scope (e.g. `type Distance
    // <- Meters;` when `Meters` lives in an unimported module) would
    // otherwise register silently — `Meters` reduces to `Any` wherever
    // it's later used, with no diagnostic at all. Surface it here.
    errors.extend(let_expression::collect_undefined_aliases(context, typ));

    errors.extend(validate_named_constructors(context, typ));
    errors.extend(type_arithmetic::validate_operator_kinds(context, typ));

    let ctx_with_alias = new_context
        .push_alias(effective_var.get_name(), typ.to_owned())
        .push_record_alias(effective_var.get_name(), typ.to_owned());

    // For union aliases, register variant types in the subtype graph so that
    // get_classes() returns the correct hierarchy (e.g. Tag("Red") → Alias("Color"))
    let final_context = if let Type::Operator(TypeOperator::Union, _, _, _) = typ {
        let alias_type = Type::Alias(effective_var.get_name(), vec![], false, h.clone());
        let members = flatten_operator_union(typ);
        let new_subtypes = members.iter().fold(ctx_with_alias.subtypes.clone(), |graph, member| {
            graph.cache_subtype(member.clone(), alias_type.clone(), true)
        });
        ctx_with_alias.with_subtypes(new_subtypes)
    } else {
        ctx_with_alias
    };

    // Named type embedding (`embed field: Type`, see `embedding.rs`): for a
    // record alias with embedded fields, synthesize forwarding functions
    // for every method discovered on the embedded type(s), and splice them
    // in right after this declaration via `Lang::Lines`. The `lang` field
    // returned here must survive unchanged into transpilation — see the
    // dedicated comment on the `Lang::Alias` arm in `typing()` above.
    // Deliberately use `typ` as written, not `typ.reduce(...)`: reducing
    // would resolve an embedded field's alias (e.g. `Position`) down to
    // its underlying `Type::Record`, which no longer equals the
    // `Type::Alias("Position", ...)` that candidate methods are keyed on
    // in `get_functions_from_type`.
    let (final_lang, final_context) = if let Type::Record(fields, _) = typ {
        if fields.iter().any(|f| f.is_embedded()) {
            let (synthesized, ctx, embed_errors) =
                embedding::synthesize_embedding(&final_context, &effective_var.get_name(), fields, h);
            errors.extend(embed_errors);
            let mut lines = vec![expr.clone()];
            lines.extend(synthesized);
            (
                Lang::Lines {
                    value: lines,
                    help_data: h.clone(),
                },
                ctx,
            )
        } else {
            (expr.clone(), final_context)
        }
    } else {
        (expr.clone(), final_context)
    };

    TypeContext::new(builder::unknown_function_type(), final_lang, final_context).with_errors(errors)
}

#[inline(never)]
fn eval_assign(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Assign {
        identifier: left_expr,
        expression: right_expr,
        help_data: h,
        ..
    } = expr
    else {
        unreachable!("eval_assign: called on a non-matching expression")
    };
    let left_tc = typing(context, left_expr);
    let right_tc = typing(context, right_expr);
    let right_errors = right_tc.errors.clone();
    let mut errors = left_tc.errors;
    errors.extend(right_errors.clone());

    let left_type = left_tc.value;
    let right_type = right_tc.value;

    // `.value` and `$value` are read-only tag payload accessors.
    if let Lang::Operator {
        operator: Op::Dollar(_),
        rhs: object,
        lhs: field,
        ..
    } = left_expr.as_ref()
    {
        let field_name = match field.as_ref() {
            Lang::Variable { name, .. } | Lang::Char { value: name, .. } => Some(name.as_str()),
            _ => None,
        };
        if field_name == Some("value") {
            let object_type = typing(context, object).value;
            if field_access::contains_tag(context, &object_type) {
                let mut all_errors = errors;
                all_errors.push(TypRError::Type(TypeError::TagValueReadOnly(h.clone())));
                return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(all_errors);
            }
        }
    }
    let reduced_left_type = reduce_type(context, &left_type);
    let reduced_right_type = reduce_type(context, &right_type);

    // A reassignment must not pin the variable to the exact literal just
    // assigned (`x <- 10;` after unannotated `let x <- 0;` infers `x` as
    // the singleton `0`), and must not keep narrowing it one literal at a
    // time on every later assignment (`x <- 10;` then `x <- x + 1;`,
    // cases/0065-reassign-widen-literal). Widen a literal singleton to its
    // base kind before both the compatibility check and the type stored
    // back into context — `Type::generalize()`, the same widening
    // cases/0017-char-if-widening uses for `if` branches — leaving
    // non-literal types (aliases, records, functions, unions...)
    // untouched, so occurrence narrowing onto those still works.
    let widened_left_type = if let Lang::Variable { name, .. } = left_expr.as_ref() {
        if let Some(declared) = context.get_declared_binding(name) {
            declared
        } else if matches!(left_type, Type::Alias(..) | Type::Exact(..)) {
            reduced_left_type.clone().generalize()
        } else {
            generalize_anonymous_record_literal(reduced_left_type.clone()).generalize()
        }
    } else {
        generalize_anonymous_record_literal(reduced_left_type.clone()).generalize()
    };
    let widened_right_type = if let Lang::Variable { name, .. } = left_expr.as_ref() {
        context
            .get_declared_binding(name)
            .unwrap_or_else(|| right_type.clone().generalize())
    } else {
        right_type.clone().generalize()
    };

    if reduced_right_type.is_subtype(&widened_left_type, context).0 {
        let Some(var) = Var::from_language((**left_expr).clone()).map(|v| v.set_type(widened_right_type.clone()))
        else {
            let new_context = match field_write_retype(context, left_expr, &widened_right_type) {
                Some((var, record)) => context.clone().push_var_type(var, record, context),
                None => context.clone(),
            };
            return TypeContext::new(widened_right_type, expr.clone(), new_context).with_errors(errors);
        };
        TypeContext::new(
            widened_right_type.clone(),
            expr.clone(),
            context.clone().push_var_type(var, widened_right_type, context),
        )
        .with_errors(errors)
    } else {
        // Report the widened type the check actually used (`bool`,
        // not the literal `false` an unannotated `let` inferred).
        errors.push(TypRError::Type(TypeError::Let(
            widened_left_type.set_help_data(h.clone()),
            right_type.clone(),
        )));
        TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
    }
}

#[inline(never)]
fn eval_type_constructor(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::TypeConstructor {
        name,
        parameters,
        category,
        ..
    } = expr
    else {
        unreachable!("eval_type_constructor: called on a non-matching expression")
    };
    let new_context = context
        .clone()
        .push_type_constructor(name.clone(), parameters.to_vec(), *category);
    (builder::empty_type(), expr.clone(), new_context).into()
}

#[inline(never)]
fn eval_test_block(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::TestBlock { value: body, .. } = expr else {
        unreachable!("eval_test_block: called on a non-matching expression")
    };
    //Needed to be type checked
    let tc = typing(context, body);
    TypeContext::new(builder::unknown_function_type(), expr.clone(), context.clone()).with_errors(tc.errors)
}

#[inline(never)]
fn eval_module(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Module {
        name: module_name,
        body: members,
        help_data: h,
        module_position,
        ..
    } = expr
    else {
        unreachable!("eval_module: called on a non-matching expression")
    };
    let is_contract = *module_position == ModulePosition::Contract;
    // Cycle detection: if this module is already being type-checked
    // (modules_in_progress set), a `use Module::*;` inside its body
    // has created a circular dependency chain.
    if context.is_module_in_progress(module_name) {
        return TypeContext::new(builder::empty_type(), expr.clone(), context.clone()).with_errors(vec![
            TypRError::Type(TypeError::CircularModuleDependency {
                module_name: module_name.clone(),
                help_data: h.clone(),
            }),
        ]);
    }

    // Per-module incremental cache (project builds only; inert
    // elsewhere — see module_cache.rs). On a hit, the body is not
    // re-typed: the enclosing context is rebuilt by replaying the
    // exact same operations as the miss path below, with the cached
    // module type and restored inner context.
    let cache_key = module_cache::cache_key_for(module_name, context);
    if let Some(key) = cache_key {
        if let Some(entry) = module_cache::get(key) {
            let inner = entry.restore_inner(context);
            let module_var = Var::from_name(module_name);
            let final_context = context
                .clone()
                .push_var_type(module_var, entry.module_type.clone(), context)
                .merge_record_aliases(&inner)
                .hoist_aliases(&inner)
                .store_module_inner_context(module_name, &inner)
                .cache_processed_module(module_name, entry.module_type.clone());
            return TypeContext::new(builder::empty_type(), expr.clone(), final_context);
        }
    }

    let module_expr = if members.len() > 1 {
        Lang::Lines {
            value: members.to_vec(),
            help_data: h.clone(),
        }
    } else if let Some(first) = members.iter().next() {
        first.clone()
    } else {
        return TypeContext::new(builder::empty_type(), expr.clone(), context.clone());
    };
    // Type-check the module body starting from the *enclosing* context
    // (so top-level `mod`/`use`/`let` bindings declared earlier in the
    // same file are visible from inside the module), with opaque
    // aliases made transparent — module-internal functions see through
    // them.
    // A module body is its own R environment: its functions overload each other,
    // not those of the enclosing scope.
    let internal_context = context
        .clone()
        .without_overloads()
        .set_in_module_body()
        .mark_module_in_progress(module_name);
    let typing_context = typing(&internal_context, &module_expr);

    // Collect opaque alias names declared in this module so we can
    // re-opacify them in exported function signatures.
    let opaque_names: std::collections::HashSet<String> = members
        .iter()
        .filter_map(|m| match m {
            Lang::Alias { identifier: id, .. } => {
                Var::try_from(id).ok().filter(|v| v.get_opacity()).map(|v| v.get_name())
            }
            _ => None,
        })
        .collect();

    // Re-opacify any alias in `ty` whose name is in `opaque_names`.
    fn reify_opaque(ty: Type, opaque_names: &std::collections::HashSet<String>) -> Type {
        match ty {
            Type::Alias(name, params, _, h) if opaque_names.contains(&name) => Type::Alias(name, params, true, h),
            Type::Function(args, ret, h) => Type::Function(
                args.into_iter()
                    .map(|a| ArgumentType::new(&a.get_argument_str(), &reify_opaque(a.get_type(), opaque_names)))
                    .collect(),
                Box::new(reify_opaque(*ret, opaque_names)),
                h,
            ),
            other => other,
        }
    }

    // Build public member types for the module's Type::Module.
    // For opaque aliases, export the opaque alias type (not the underlying type)
    // so callers outside the module cannot see through it.
    let pub_arg_types: Vec<ArgumentType> = members
        .iter()
        .filter_map(|member| match member {
            Lang::Let {
                variable: var,
                is_public: true,
                ..
            } => Var::try_from(var).ok().map(|v| {
                let var_type = typing_context
                    .context
                    .get_type_from_variable(&v)
                    .unwrap_or_else(|_| builder::empty_type());
                let reified = reify_opaque(var_type, &opaque_names);
                let exported = reduce_type(&typing_context.context, &reified);
                ArgumentType::new(&v.get_name(), &exported)
            }),
            Lang::Alias {
                identifier: exp,
                target_type: typ,
                is_public: true,
                ..
            } => Var::try_from(exp).ok().map(|v| {
                let exported_type = if v.get_opacity() {
                    v.clone().to_alias_type()
                } else {
                    // Resolve the alias against the module's own context
                    // (where e.g. `Circle` is registered) before exporting:
                    // otherwise a re-exported alias-to-alias (`type Object <-
                    // Circle;`) leaks an unresolved reference that importing
                    // files can't reduce, since they only import `Object`.
                    reduce_type(&typing_context.context, typ)
                };
                ArgumentType::new(&v.get_name(), &exported_type)
            }),
            // A contract module (rfcs/0000-module-contracts.md) exports its nested modules
            // (`spec::coords`) and its signatures, which stand for promised members.
            Lang::Module { name, .. } if is_contract => typing_context
                .context
                .get_type_from_variable(&Var::from_name(name))
                .ok()
                .map(|t| ArgumentType::new(name, &t)),
            Lang::Signature {
                identifier,
                target_type,
                ..
            } if is_contract => Some(ArgumentType::new(
                &identifier.get_name(),
                &reduce_type(&typing_context.context, target_type),
            )),
            _ => None,
        })
        .collect();

    // Collect names of private members so `use module::Name` on a private member
    // emits a "private, add @pub" error instead of a generic "undefined" error.
    let priv_member_names: Vec<String> = members
        .iter()
        .filter_map(|member| match member {
            Lang::Let {
                variable: var,
                is_public: false,
                ..
            } => Var::try_from(var).ok().map(|v| v.get_name()),
            Lang::Alias {
                identifier: exp,
                is_public: false,
                ..
            } => Var::try_from(exp).ok().map(|v| v.get_name()),
            _ => None,
        })
        .collect();

    // Register only the module itself — members must be imported explicitly via `use`
    let module_type = Type::Module(pub_arg_types, priv_member_names, h.clone());
    let module_var = Var::from_name(module_name);
    let final_context = context
        .clone()
        .push_var_type(module_var, module_type.clone(), context)
        // The module's internal record aliases are otherwise dropped here
        // for encapsulation, but R's S3 class system has no such privacy
        // boundary: the whole-program registry must still see them so
        // sibling modules' structural supertypes are found at codegen time.
        .merge_record_aliases(&typing_context.context)
        // Same whole-program rationale for the auto-generated structural
        // aliases (`ArrayN`, `FunctionN`, …) registered while typing the
        // module body: sibling modules dispatch on their class names
        // (`new_x.Array1`) and `types.R` must emit their `as.ArrayN`
        // casts. User-declared aliases stay module-scoped.
        .hoist_aliases(&typing_context.context)
        // Cache the inner context so transpilation can use it directly
        // without re-running typing() on the module body.
        .store_module_inner_context(module_name, &typing_context.context)
        // Cache the module type so UseModule can resolve it from cache
        // instead of walking the variable-path chain.
        .cache_processed_module(module_name, module_type.clone());

    // Persist for the next build — only clean modules are cached.
    if let Some(key) = cache_key {
        if typing_context.errors.is_empty() {
            module_cache::put(
                key,
                &module_cache::ModuleCacheEntry::capture(&module_type, &typing_context.context),
            );
        }
    }

    TypeContext::new(builder::empty_type(), expr.clone(), final_context).with_errors(typing_context.errors)
}

#[inline(never)]
fn eval_import_from(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::ImportFrom {
        package,
        functions,
        help_data: h,
    } = expr
    else {
        unreachable!("eval_import_from: called on a non-matching expression")
    };
    let mut new_context = context.clone();
    for fn_name in functions {
        let r_name = format!("{}::{}", package, fn_name);
        if !new_context.import_from_fns.iter().any(|(n, _)| n == fn_name) {
            new_context.import_from_fns.push((fn_name.clone(), r_name));
        }
    }
    TypeContext::new(builder::empty_type(), expr.clone(), new_context)
}

#[inline(never)]
fn eval_unknown_function(context: &Context, expr: &Lang) -> TypeContext {
    (builder::unknown_function_type(), expr.clone(), context.clone()).into()
}

fn get_gen_type(ctx: &Context, type1: &Type, type2: &Type) -> Option<Vec<(Type, Type)>> {
    match (type1, type2) {
        (_, Type::Any(_)) => Some(vec![]),
        (Type::Integer(i, _), Type::Integer(j, _)) => (j.gen_of(i) || i == j).then_some(vec![]),
        (Type::Char(c, _), Type::Char(d, _)) => (d.gen_of(c) || d == c).then_some(vec![]),
        (Type::Alias(name1, params1, _, _), Type::Alias(name2, params2, _, _)) => {
            if name1 == name2 && params1.len() == params2.len() {
                let res = params1
                    .iter()
                    .zip(params2.iter())
                    .flat_map(|(p1, p2)| get_gen_type(ctx, p1, p2))
                    .flatten()
                    .collect::<Vec<_>>();
                Some(res)
            } else {
                None
            }
        }
        (Type::Alias(_, params1, _, _), Type::Generic(_, _)) => {
            let res = params1.iter().map(|p| (p.clone(), type2.clone())).collect();
            Some(res)
        }
        (Type::Tag(_, _, _), Type::Generic(_, _)) => Some(vec![(type1.clone(), type2.clone())]),
        (_, Type::Generic(_, _))
        | (_, Type::IndexGen(_, _))
        | (_, Type::LabelGen(_, _))
        | (_, Type::KindedGen(_, _, _))
        | (_, Type::Interface(_, _)) => Some(vec![(type1.clone(), type2.clone())]),
        (Type::Function(args1, ret_typ1, _), Type::Function(args2, ret_typ2, _)) => {
            if args1.len() != args2.len() {
                return None;
            }
            let mut res = Vec::new();
            for (arg1, arg2) in args1.iter().zip(args2.iter()) {
                let (t1, t2) = (arg1.get_type(), arg2.get_type());
                if t1.has_generic() || t2.has_generic() {
                    // Still open: collect the bindings, their consistency is
                    // checked when they are merged.
                    if let Some(gen) = get_gen_type(ctx, &t1, &t2) {
                        res.extend(gen);
                    }
                } else if !t2.is_subtype_raw(&t1, ctx) {
                    // Parameters are contravariant (decision 0051).
                    return None;
                }
            }
            if ret_typ1.has_generic() || ret_typ2.has_generic() {
                if let Some(gen) = get_gen_type(ctx, ret_typ1, ret_typ2) {
                    res.extend(gen);
                }
            } else if !matches!(**ret_typ1, Type::Any(_)) && !ret_typ1.is_subtype_raw(ret_typ2, ctx) {
                // `Any` is what a lambda body yields before specialization.
                return None;
            }
            Some(res)
        }
        // `[#N, T] & length(> 0)`: generics live in the base, the refinements
        // are decided at the boundary (`coerce_to`).
        (Type::Refined(b1, _, _), Type::Refined(b2, _, _)) => get_gen_type(ctx, b1, b2),
        (Type::Refined(b1, _, _), t2) => get_gen_type(ctx, b1, t2),
        (t1, Type::Refined(b2, _, _)) => get_gen_type(ctx, t1, b2),
        (Type::Vec(_, _, typ1, _), Type::Vec(_, _, typ2, _)) => {
            let gen1 = get_gen_type(ctx, &type1.vec_length()?, &type2.vec_length()?);
            let gen2 = get_gen_type(ctx, typ1, typ2);
            match (gen1, gen2) {
                (None, _) | (_, None) => None,
                (Some(g1), Some(g2)) => Some(g1.iter().chain(g2.iter()).cloned().collect()),
            }
        }
        (Type::Record(v1, _), Type::Record(v2, _)) => {
            // Fields live in a `HashSet`: pair them by name, never by
            // iteration order (a positional `zip` bound `T` to a random
            // field's type, so the same program type-checked or not
            // depending on the hasher's seed).
            let mut res: HashSet<(Type, Type)> = HashSet::new();
            for argt2 in v2.iter() {
                match v1
                    .iter()
                    .find(|argt1| argt1.get_argument_str() == argt2.get_argument_str())
                {
                    Some(argt1) => {
                        let gen1 = get_gen_type(ctx, &argt1.get_argument(), &argt2.get_argument()).unwrap_or(vec![]);
                        // A shared field whose types cannot be matched makes
                        // the whole record a mismatch — it used to be
                        // silently ignored, so any record was accepted for
                        // any other record parameter.
                        let gen2 = get_gen_type(ctx, &argt1.get_type(), &argt2.get_type())?;
                        res.extend(gen1);
                        res.extend(gen2);
                    }
                    // The parameter requires a field the argument lacks.
                    None if matches!(argt2.get_argument(), Type::Char(_, _)) => return None,
                    None => {}
                }
            }
            let res = res.into_iter().collect::<Vec<_>>();
            Some(res)
        }
        (Type::Tag(name1, inner1, _), Type::Tag(name2, inner2, _)) if name1 == name2 => {
            if matches!(
                inner2.as_ref(),
                Type::Generic(_, _) | Type::IndexGen(_, _) | Type::LabelGen(_, _) | Type::KindedGen(_, _, _)
            ) {
                let inner_type: Type = (**inner2).clone();
                Some(vec![(type1.clone(), inner_type)])
            } else {
                get_gen_type(ctx, inner1, inner2)
            }
        }
        (Type::Tag(tag_name, inner, _), Type::Alias(alias_name, params, _, _)) => {
            if params.len() == 1 {
                get_gen_type(ctx, inner, &params[0])
            } else {
                None
            }
        }
        (Type::Tag(tag_name, inner, _), Type::Operator(TypeOperator::Union, t1, t2, _)) => {
            let t1_inner: &Type = t1.as_ref();
            let t2_inner: &Type = t2.as_ref();
            match (t1_inner, t2_inner) {
                (Type::Tag(name1, _, _), _) if name1 == tag_name => {
                    let t1_val: Type = (**t1).clone();
                    Some(vec![(type1.clone(), t1_val)])
                }
                (_, Type::Tag(name2, _, _)) if name2 == tag_name => {
                    let t2_val: Type = (**t2).clone();
                    Some(vec![(type1.clone(), t2_val)])
                }
                _ => None,
            }
        }
        // A transparent alias can't be judged without its definition: against
        // an empty context it reduces to `Any`, which every type is a subtype
        // of, so any argument would match any alias parameter. Let the caller
        // retry on the reduced types (`match_types_to_generic`).
        (_, Type::Alias(_, _, false, _)) => None,
        (t1, t2) if t1.is_subtype(t2, &Context::empty()).0 => Some(vec![]),
        _ => None,
    }
}

//Check if we really have a type (type1) matched with a genery (type2)
pub fn match_types_to_generic(ctx: &Context, type1: &Type, type2: &Type) -> Option<Vec<(Type, Type)>> {
    // Try unification on the unreduced types first so that alias type parameters
    // are preserved (e.g. Factor<[2, char]> vs Factor<L> → L = [2, char]).
    // Reducing non-opaque aliases first would collapse both to `int`, losing L.
    //
    // G2 (audit_type_checking.md): `try_unify` distinguishes "these two
    // don't unify at all" (`None`) from "they unify with no new bindings"
    // (`Some(vec![])`) — a real sub-unification failure now fails this whole
    // candidate instead of silently contributing zero bindings and letting
    // the caller believe the match succeeded.
    let collect = |vec: Vec<(Type, Type)>| -> Option<Vec<(Type, Type)>> {
        let mut result = Vec::new();
        for (arg, par) in &vec {
            result.extend(unification::try_unify(ctx, arg, par)?);
        }
        Some(result)
    };
    if let Some(result) = get_gen_type(ctx, type1, type2).and_then(collect) {
        return Some(result);
    }
    // Fall back to reduced types (handles cases where aliases must be expanded
    // to discover compatibility, e.g. opaque aliases vs primitives).
    let type1 = reduce_type(ctx, type1);
    let type2 = reduce_type(ctx, type2);
    get_gen_type(ctx, &type1, &type2).and_then(collect)
}

fn are_homogenous_types(types: &[Type]) -> bool {
    types.windows(2).all(|w| w[0].to_category() == w[1].to_category())
}

trait WithLang2 {
    fn with_lang(self, expr: &Lang, context: &Context) -> (Type, Lang, Context);
}

impl WithLang2 for Type {
    fn with_lang(self, expr: &Lang, context: &Context) -> (Type, Lang, Context) {
        (self, expr.clone(), context.clone())
    }
}

/// Type-check a homogeneous container literal (Array, Vector, Sequence).
///
/// - `type_prefix`: the string prefix for the type representation ("", "Vec", "Seq")
/// - `empty_elem_type`: the element type used when the container is empty ("Empty" or "Any")
/// - `reduce`: whether to alias-reduce element types before checking homogeneity
/// - `generalize`: whether to generalize the element type when all elements share a type
///
/// `x$a <- v` / `x.a <- v` on a variable of anonymous record type: the field
/// takes the (widened) type of `v`, as a variable does on reassignment
/// (cases/0065). Without it, `let x <- list(a = 1); x$a <- 5;` left `x` typed
/// `list{a: 1}` (cases/0130). A named alias (`Point`) keeps its declared type:
/// its fields are already declared, and the write was checked against them.
fn generalize_anonymous_record_literal(ty: Type) -> Type {
    match ty {
        Type::Record(fields, h) => {
            let fields = fields
                .into_iter()
                .map(|f| f.clone().set_type(generalize_anonymous_record_literal(f.get_type())))
                .collect();
            Type::Record(fields, h)
        }
        Type::Tuple(types, h) => {
            let types = types.into_iter().map(generalize_anonymous_record_literal).collect();
            Type::Tuple(types, h)
        }
        Type::Vec(kind, length, inner, h) => {
            Type::Vec(kind, length, Box::new(generalize_anonymous_record_literal(*inner)), h)
        }
        other => other.generalize(),
    }
}

fn field_write_retype(context: &Context, target: &Lang, value_type: &Type) -> Option<(Var, Type)> {
    fn retype_record_field(context: &Context, ty: &Type, chain: &[String], value_type: &Type) -> Option<Type> {
        let reduced = ty.reduce(context);
        match (reduced, chain.split_first()) {
            (Type::Record(fields, h), Some((field, rest))) => {
                let mut changed = false;
                let fields = fields
                    .into_iter()
                    .map(|arg| {
                        if arg.get_argument_str() != *field {
                            arg
                        } else if rest.is_empty() {
                            changed = true;
                            arg.set_type(generalize_anonymous_record_literal(value_type.clone()))
                        } else {
                            changed = true;
                            match retype_record_field(context, &arg.get_type(), rest, value_type) {
                                Some(new_type) => arg.set_type(new_type),
                                None => arg,
                            }
                        }
                    })
                    .collect();
                changed.then(|| Type::Record(fields, h))
            }
            (Type::Exact(inner, h), Some((_, _))) => {
                retype_record_field(context, &inner, chain, value_type).map(|inner| Type::Exact(Box::new(inner), h))
            }
            _ => None,
        }
    }

    let Lang::Operator {
        rhs: object,
        lhs: field,
        ..
    } = target
    else {
        return None;
    };
    let mut chain = Vec::new();
    let mut current = target;
    while let Lang::Operator {
        operator: Op::Dollar(_),
        rhs,
        lhs,
        ..
    } = current
    {
        let Lang::Variable { name, .. } = lhs.as_ref() else {
            return None;
        };
        chain.push(name.clone());
        current = rhs;
    }
    chain.reverse();
    let root = Var::from_language(current.clone())?;
    let Lang::Variable { .. } = field.as_ref() else {
        return None;
    };
    let current_type = context.get_type_from_variable(&root).ok()?;
    let record = retype_record_field(context, &current_type, &chain, value_type)?;
    Some((root.set_type(record.clone()), record))
}

fn typing_container(
    context: &Context,
    expr: &Lang,
    exprs: &[Lang],
    h: &HelpData,
    type_prefix: &str,
    empty_elem_type: &str,
    reduce: bool,
    generalize: bool,
) -> TypeContext {
    let type_contexts: Vec<_> = exprs.iter().map(|e| typing(context, e)).collect();
    let mut errors: Vec<TypRError> = type_contexts.iter().flat_map(|tc| tc.errors.clone()).collect();
    let raw_types: Vec<_> = type_contexts.iter().map(|tc| tc.value.clone()).collect();
    let types: Vec<_> = type_contexts
        .iter()
        .map(|tc| {
            if reduce {
                tc.value.reduce(context)
            } else {
                tc.value.clone()
            }
        })
        .collect();

    // `[1, NA, 3]` is a `[3, int | NA]`: one vector whose elements may be missing.
    let without_na: Vec<Type> = types.iter().filter(|t| !matches!(t, Type::NA(_))).cloned().collect();
    let has_na = generalize && !without_na.is_empty() && without_na.len() < types.len();

    let new_type = if exprs.is_empty() {
        format!("{}[0, {}]", type_prefix, empty_elem_type)
            .parse::<Type>()
            .unwrap()
            .set_help_data(h.clone())
    } else if are_homogenous_types(&types) {
        // `reduce` exists so a *mixed* nominal/anonymous-record literal
        // (`[Point:{...}, :{x=1,y=2}]`) still unifies once both sides reduce
        // to the same structural shape — it isn't meant to erase the nominal
        // alias name of an otherwise-homogeneous array. Prefer the raw
        // (unreduced) element type when the elements already agree on it
        // without reduction: losing the name here (e.g. `Point` collapsing
        // to `list{x:int,y:int}`) breaks any later interface-method dispatch
        // keyed on the alias name (`Context::get_functions_from_type` looks
        // up by nominal type, not structural shape).
        let representative = if are_homogenous_types(&raw_types) {
            &raw_types[0]
        } else {
            &types[0]
        };
        let elem = if generalize {
            representative.clone().generalize()
        } else {
            representative.clone()
        };
        // Only the container is parsed: the element type is put back as is,
        // since a printed rigid (`__rigid_0` → `.RIGID_0`) does not parse back
        // to itself (cases/0128).
        let shell = format!("{}[{}, Any]", type_prefix, exprs.len())
            .parse::<Type>()
            .unwrap()
            .set_help_data(h.clone());
        match shell {
            Type::Vec(kind, len, _, vh) => Type::Vec(kind, len, Box::new(elem), vh),
            other => other,
        }
    } else if has_na && are_homogenous_types(&without_na) {
        let elem = builder::union_type(&[without_na[0].clone().generalize(), builder::na_type()]);
        let shell = format!("{}[{}, Any]", type_prefix, exprs.len())
            .parse::<Type>()
            .unwrap()
            .set_help_data(h.clone());
        match shell {
            Type::Vec(kind, len, _, vh) => Type::Vec(kind, len, Box::new(elem), vh),
            other => other,
        }
    } else {
        errors.push(TypRError::Type(TypeError::WrongExpression(h.clone())));
        format!("{}[{}, Any]", type_prefix, exprs.len())
            .parse::<Type>()
            .unwrap()
            .set_help_data(h.clone())
    };

    TypeContext::new(new_type.clone(), expr.clone(), context.clone().push_types(&[new_type])).with_errors(errors)
}

/// A type is *scalar* (in the `c(...)` sense) when it is not a container,
/// i.e. neither a vector/array, a record (`list { ... }`) nor a tuple.
fn is_scalar_type(t: &Type) -> bool {
    !matches!(t, Type::Vec(..) | Type::Record(..) | Type::Tuple(..))
}

/// Statically add the sizes of vectors being concatenated.
/// When every index is a concrete integer the sum is computed; otherwise the
/// symbolic sum is preserved through nested `Type::Operator(Addition, …)` nodes.
fn vec_index_sum(indices: &[Type], h: &HelpData) -> Type {
    let concrete: Option<i32> = indices.iter().try_fold(0i32, |acc, t| match t {
        Type::Integer(Tint::Val(n), _) => Some(acc + n),
        _ => None,
    });
    match concrete {
        Some(sum) => Type::Integer(Tint::Val(sum), h.clone()),
        None => indices
            .iter()
            .cloned()
            .reduce(|a, b| Type::Operator(TypeOperator::Addition, Box::new(a), Box::new(b), h.clone()))
            .unwrap_or_else(|| Type::Integer(Tint::Unknown, h.clone())),
    }
}

/// Rule 1 — vector concatenation: every argument is a vector/array sharing the
/// same element type `T`. Result: `Vec[Σ nᵢ, T]`.
fn try_concat_vectors(types: &[Type], h: &HelpData) -> Option<Type> {
    let mut indices = Vec::new();
    let mut elem: Option<Type> = None;
    for t in types {
        match t {
            Type::Vec(vt, _, el, _) if vt.is_vector() || vt.is_array() => {
                let el_gen = (**el).clone().generalize();
                match &elem {
                    None => elem = Some(el_gen),
                    Some(e) if *e == el_gen => {}
                    _ => return None, // heterogeneous element types
                }
                indices.extend(t.vec_length());
            }
            _ => return None,
        }
    }
    let elem = elem?;
    Some(Type::vec(VecType::Vector, vec_index_sum(&indices, h), elem, h.clone()))
}

/// Rule 2 (records) — list concatenation: every argument is a record. Result is
/// the structural union of all fields (no renaming, no merging).
fn try_concat_records(types: &[Type], h: &HelpData) -> Option<Type> {
    let mut merged: HashSet<ArgumentType> = HashSet::new();
    for t in types {
        match t {
            Type::Record(fields, _) => merged.extend(fields.iter().cloned()),
            _ => return None,
        }
    }
    Some(Type::Record(merged, h.clone()))
}

/// Rule 2 (tuples) — tuple concatenation: every argument is a tuple. Result is
/// the positional concatenation of all element types.
fn try_concat_tuples(types: &[Type], h: &HelpData) -> Option<Type> {
    let mut merged: Vec<Type> = Vec::new();
    for t in types {
        match t {
            Type::Tuple(items, _) => merged.extend(items.iter().cloned()),
            _ => return None,
        }
    }
    Some(Type::Tuple(merged, h.clone()))
}

/// Rule 3 — homogeneous scalar vector: every argument is a scalar of the same
/// type `T`. Result: `Vec[n, T]`. Never captures vectors, records or tuples.
fn try_homogeneous_scalars(types: &[Type], n: usize, h: &HelpData) -> Option<Type> {
    if !types.iter().all(is_scalar_type) {
        return None;
    }
    let elem = if let Some(any) = types.iter().find(|t| matches!(t, Type::Any(_))) {
        any.clone()
    } else if are_homogenous_types(types) {
        types[0].clone().generalize()
    } else {
        return None;
    };
    Some(Type::vec(
        VecType::Vector,
        builder::integer_type(n as i32),
        elem,
        h.clone(),
    ))
}

/// `c(1, NA, 3)`: a vector of `int | NA`.
fn try_scalars_with_na(types: &[Type], h: &HelpData) -> Option<Type> {
    let known: Vec<Type> = types.iter().filter(|t| !matches!(t, Type::NA(_))).cloned().collect();
    let has_na = !known.is_empty() && known.len() < types.len();
    if !has_na || !known.iter().all(is_scalar_type) || !are_homogenous_types(&known) {
        return None;
    }
    let elem = builder::union_type(&[known[0].clone().generalize(), builder::na_type()]);
    Some(Type::vec(
        VecType::Vector,
        builder::integer_type(types.len() as i32),
        elem,
        h.clone(),
    ))
}

/// Type-check a `c(...)` expression (`Lang::Vector`) following the polymorphic
/// resolution order of the `c(...)` specification:
///   1. vector concatenation,
///   2. list (record) / tuple concatenation,
///   3. homogeneous scalar vector,
///   4. type error.
fn typing_vector(context: &Context, expr: &Lang, exprs: &[Lang], h: &HelpData) -> TypeContext {
    let type_contexts: Vec<_> = exprs.iter().map(|e| typing(context, e)).collect();
    let mut errors: Vec<TypRError> = type_contexts.iter().flat_map(|tc| tc.errors.clone()).collect();
    let types: Vec<Type> = type_contexts.iter().map(|tc| tc.value.reduce(context)).collect();

    let new_type = if types.is_empty() {
        // c() -> Vec[0, Any]
        Type::vec(VecType::Vector, builder::integer_type(0), Type::default(), h.clone())
    } else if let Some(t) = try_concat_vectors(&types, h) {
        t
    } else if let Some(t) = try_concat_records(&types, h) {
        t
    } else if let Some(t) = try_concat_tuples(&types, h) {
        t
    } else if let Some(t) = try_homogeneous_scalars(&types, exprs.len(), h) {
        t
    } else if let Some(t) = try_scalars_with_na(&types, h) {
        t
    } else {
        // Rule 4 — no rule applies: incompatible arguments for c(...).
        errors.push(TypRError::Type(TypeError::WrongExpression(h.clone())));
        Type::vec(
            VecType::Vector,
            builder::integer_type(exprs.len() as i32),
            Type::default(),
            h.clone(),
        )
    };

    TypeContext::new(new_type.clone(), expr.clone(), context.clone().push_types(&[new_type])).with_errors(errors)
}

/// Resolves the type of a module member (alias or variable) reached by walking
/// `module_path` (e.g. `["a", "b"]` for `a$b$<member_name>`) through nested
/// `Type::Module` values. Returns `None` if `module_path` is empty, or if any
/// segment (including the final `member_name`) can't be resolved.
pub fn resolve_module_member_type(context: &Context, module_path: &[String], member_name: &str) -> Option<Type> {
    if module_path.is_empty() {
        return None;
    }
    let module_type = context.get_types_from_name(&module_path[0]).into_iter().next();
    let resolved = module_path[1..].iter().fold(module_type, |acc, seg| {
        acc.and_then(|t| {
            if let Type::Module(fields, _, _) = t.reduce(context) {
                fields
                    .iter()
                    .find(|f| f.get_argument_str() == *seg)
                    .map(|f| f.get_type())
            } else {
                None
            }
        })
    });
    resolved.and_then(|t| {
        if let Type::Module(fields, _, _) = t.reduce(context) {
            fields
                .iter()
                .find(|f| f.get_argument_str() == member_name)
                .map(|f| f.get_type())
        } else {
            None
        }
    })
}

/// `name<Type>` (turbofish-style forced S3 dispatch): the parser already
/// stores an explicit `<Type>` annotation on an identifier as that
/// identifier's `related_type` (see `variable_helper`, parsing/elements.rs).
/// The transpiler's `Lang::FunctionApp`/`Lang::Variable` arms bind straight
/// to `name.<Suffix>`, bypassing `UseMethod` at runtime — so without this
/// check, forcing a type with no matching implementation would silently
/// transpile to a call to a nonexistent R function and only fail at runtime.
/// Called both from the bare-reference `Lang::Variable` arm below and from
/// `function_application::function_application` (the call-site case),
/// since a call's callee never reaches this module's generic `typing()`
/// dispatch — `apply_from_variable` resolves it directly from the `Var`.
/// Only applies to genuine dispatch functions — the same `is_method`
/// predicate `Var::display_type` uses (var.rs) to decide whether to suffix
/// at all.
pub fn validate_forced_dispatch(context: &Context, var: &Var) -> Option<TypRError> {
    let forced_type = var.get_type();
    if matches!(forced_type, Type::Empty(_)) {
        return None;
    }
    let overloads = context.get_functions_from_name(&var.get_name());
    let is_dispatch_fn = overloads.iter().any(|(v, _)| !matches!(v.get_type(), Type::Empty(_)));
    if !is_dispatch_fn {
        return None;
    }
    let dispatch_types: Vec<Type> = overloads
        .iter()
        .map(|(v, _)| v.get_type())
        .filter(|t| !matches!(t, Type::Empty(_)))
        .collect();
    let has_match = match &forced_type {
        Type::Any(_) => dispatch_types.iter().any(|t| {
            matches!(t, Type::Any(_))
                || matches!(t, Type::Alias(n, _, _, _) if context.resolves_to_foreign_alias(n))
                || (facets::interface_facet(context, t).is_some() && facets::record_facet(context, t).is_none())
        }),
        ty => {
            let forced_class = context.get_class_unquoted(ty);
            dispatch_types
                .iter()
                .any(|t| context.get_class_unquoted(t) == forced_class)
        }
    };
    if has_match {
        None
    } else {
        Some(TypRError::Type(TypeError::NoDispatchImplementation(
            var.get_name(),
            forced_type,
            dispatch_types,
            var.get_help_data(),
        )))
    }
}

//main
pub fn typing(context: &Context, expr: &Lang) -> TypeContext {
    let at_return = context.is_return_position();
    // `Lines`/`Scope`/`If`/`Return` hand the return position on to the
    // expressions they contain; anything else is itself the value returned,
    // and its own operands are not in return position.
    let delegates = matches!(
        expr,
        Lang::Lines { .. } | Lang::Scope { .. } | Lang::If { .. } | Lang::Return { .. }
    );
    let mut result = if at_return && !delegates {
        typing_impl(&context.clone().set_return_position(false), expr)
    } else {
        typing_impl(context, expr)
    };
    if at_return && !delegates && !result.has_errors() {
        // Refined return type (plan Phase 5): a value whose refinement is not
        // proven but not refuted is accepted, and checked at run time.
        if let Some(expected) = context.get_expected_return_type() {
            match coerce_to(&result.value, &expected, &result.context) {
                Coercion::Runtime(set) => {
                    result.context = result.context.add_refinement_obligation(&expr.get_help_data(), set);
                    result.value = expected.reduce(&result.context);
                }
                Coercion::Reject => {
                    if let Some(obs) = field_obligations(expr, &result.value, &expected, &result.context) {
                        result.context = with_obligations(result.context.clone(), obs);
                        result.value = expected.reduce(&result.context);
                    }
                }
                Coercion::Static => {}
            }
        }
    }
    // The flag describes where `expr` sits, not what its operands did to it.
    result.context = result.context.set_return_position(at_return);
    type_recorder::record(expr, &result.value);
    result
}

/// Dispatches `expr` to the function that types its variant.
///
/// Every arm is a single call on purpose. Each nested expression adds one
/// `typing_impl` frame to the stack, and an unoptimized (debug) build gives
/// every temporary of every arm its own stack slot instead of sharing them
/// between arms. With the arm bodies written inline, one frame took about
/// 285 KiB: six nested calls (`let f <- fn(a) { a.g().h() }`) overflowed the
/// 2 MiB stack of a test thread. Keep new arms as a call to an
/// `#[inline(never)]` function rather than writing their body here.
fn typing_impl(context: &Context, expr: &Lang) -> TypeContext {
    match expr {
        Lang::Number { .. }
        | Lang::Integer { .. }
        | Lang::Bool { .. }
        | Lang::Char { .. }
        | Lang::Null(_)
        | Lang::Empty(_)
        | Lang::NA(_)
        | Lang::Dots(_)
        | Lang::VecBlock { .. }
        | Lang::RBlock { .. }
        | Lang::Comment { .. }
        | Lang::ModuleImport { .. }
        | Lang::Import { .. }
        | Lang::Test { .. }
        | Lang::Use { .. }
        | Lang::GenFunc { .. } => typing_leaf(context, expr),
        Lang::Break(..) => typing_break(context, expr),
        Lang::Next(..) => typing_next(context, expr),
        Lang::Loop { .. } => typing_loop(context, expr),
        Lang::Operator {
            operator: Op::And(_) | Op::Or(_),
            ..
        } => typing_boolean_operator(context, expr),
        Lang::Operator {
            operator: Op::Eq(_)
            | Op::NotEq(_)
            | Op::LesserOrEqual(_)
            | Op::GreaterOrEqual(_)
            | Op::GreaterThan(_)
            | Op::LesserThan(_),
            ..
        } => typing_comparison(context, expr),
        Lang::Operator {
            operator: Op::Dot(_),
            rhs: e1,
            lhs: e2,
            ..
        }
        | Lang::Operator {
            operator: Op::Pipe(_),
            rhs: e1,
            lhs: e2,
            ..
        } => dot_pipe_access(context, expr, e1, e2),
        Lang::Operator {
            operator: Op::Dollar(hd),
            rhs: e1,
            lhs: e2,
            ..
        } => dollar_access(context, expr, e1, e2, hd),
        Lang::Operator {
            operator: Op::RecordUpdate(hd) | Op::RecordExtend(hd),
            rhs: e1,
            lhs: e2,
            ..
        } => dollar_access(context, expr, e1, e2, hd),
        Lang::Operator { .. } => typing_operator_call(context, expr),
        Lang::Function {
            parameters: params,
            return_type: ret_ty,
            body,
            help_data: h,
        } => function(context, expr, params, ret_ty, body, h),
        Lang::PartialApp {
            function: target,
            arguments,
            help_data: h,
        } => partial_application(context, expr, target, arguments, h),
        Lang::Lines { .. } => typing_lines(context, expr),
        Lang::FunctionApp {
            identifier: fn_var_name,
            arguments: values,
            help_data: h,
        } => function_application(context, fn_var_name, values, h),
        Lang::Tag { .. } => typing_tag(context, expr),
        Lang::If { .. } => typing_if(context, expr),
        Lang::Array {
            value: exprs,
            help_data: h,
        } => typing_container(context, expr, exprs, h, "", "Empty", true, true),
        Lang::Vector {
            value: exprs,
            help_data: h,
        } => typing_vector(context, expr, exprs, h),
        Lang::Sequence {
            body: exprs,
            help_data: h,
        } => typing_container(context, expr, exprs, h, "Seq", "Empty", false, false),
        Lang::List { .. } => typing_list(context, expr),
        Lang::DataFrame { .. } => typing_dataframe(context, expr),
        Lang::Match {
            target: match_exp,
            branches,
            ..
        } => match_expression(context, expr, match_exp, branches),
        Lang::ArrayIndexing { .. } => typing_array_indexing(context, expr),
        Lang::Variable { .. } => typing_variable(context, expr),
        Lang::Scope { .. } => typing_scope(context, expr),
        Lang::Tuple { .. } => typing_tuple(context, expr),
        Lang::RFunction { .. } => typing_r_function(context, expr),
        Lang::ExternBlock { .. } => typing_extern_block(context, expr),
        Lang::ForLoop { .. } => typing_for_loop(context, expr),
        Lang::Not { .. } => typing_not(context, expr),
        Lang::JSBlock(..) => typing_js_block(context, expr),
        Lang::Let { .. } => eval(context, expr),
        Lang::Assign { .. } => eval(context, expr),
        // No `.with_lang(expr)` here (unlike the other `eval()`-delegating arms below):
        // named type embedding (`embed field: Type`) rewrites the returned `lang` into a
        // `Lang::Lines` that also carries the auto-generated forwarding functions, and
        // that rewritten value must survive into transpilation. See `embedding.rs`.
        Lang::Alias { .. } => eval(context, expr),
        Lang::StateLift { .. } => state_lift::eval_state_lift(context, expr),
        Lang::Library { .. } => eval_keeping_lang(context, expr),
        Lang::TestBlock { .. } => eval_keeping_lang(context, expr),
        Lang::Signature { .. } => eval_keeping_lang(context, expr),
        // Availability bookkeeping only; read by `processes::availability`.
        Lang::Attribute { .. } => eval_keeping_lang(context, expr),
        Lang::TypeConstructor { .. } => eval_keeping_lang(context, expr),
        Lang::Return { .. } => typing_return(context, expr),
        Lang::Module { .. } => eval_keeping_lang(context, expr),
        Lang::Lambda { .. } => typing_lambda(context, expr),
        Lang::UseModule { .. } => typing_use_module(context, expr),
        Lang::ConstructorCall {
            type_name,
            fields,
            spreads,
            help_data: h,
            ..
        } if type_name == "Self" => typing_self_constructor(context, expr, fields, spreads, h),
        Lang::ConstructorCall {
            module_path,
            type_name,
            fields,
            spread,
            spreads,
            help_data: h,
        } => constructor_call(context, expr, module_path, type_name, fields, spread, spreads, h),
        Lang::ArrayConstructorCall { .. } => typing_array_constructor_call(context, expr),
        Lang::UnionConstructor { .. } => typing_union_constructor(context, expr),
        Lang::ValidatingCast { .. } => typing_validating_cast(context, expr),
        Lang::ImportFrom { .. } => eval(context, expr),
        Lang::KeyValue { value, .. } => typing(context, value),
        Lang::WhileLoop { .. } => typing_while_loop(context, expr),
        // The following variants are never a live input to typing(): each is
        // synthesized *after* typing already ran, as an AST-rewrite artifact,
        // rather than something the parser or a user program hands to
        // typing() directly. Kept as explicit no-op arms (instead of folding
        // into a wildcard) so adding a genuinely new `Lang` variant elsewhere
        // forces a compile error here instead of silently typing as `Any`
        // (see audit_type_checking.md S2).
        //   - `VecFunctionApp`: built by `build_function_lang` from an
        //     already-typed `FunctionApp` call, purely to mark vectorized
        //     codegen for the transpiler.
        //   - `Exp`: a raw, pre-rendered R-code string leaf produced by
        //     `lang_substitution`/`function_application2`; nothing left to type.
        //   - `TypePattern`: a `match` pattern (`x as int`); typed via
        //     `build_match_branch_context` in match_expression.rs, never
        //     through this general dispatcher.
        //   - `Union`: a vestigial tuple variant with no parser construction
        //     site (superseded by `Type::Operator(Union, ...)` /
        //     `UnionConstructor`); dead code kept only for exhaustiveness.
        Lang::VecFunctionApp { .. } | Lang::Exp { .. } | Lang::TypePattern { .. } | Lang::Union(_, _, _) => {
            typing_leaf(context, expr)
        }
    }
}

#[inline(never)]
fn typing_break(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Break(h) = expr else {
        unreachable!("typing_break: called on a non-matching expression")
    };
    let mut errors = Vec::new();
    if !context.is_in_loop() {
        errors.push(TypRError::Type(TypeError::LoopControlOutsideLoop(
            "break".to_string(),
            h.clone(),
        )));
    }
    TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone()).with_errors(errors)
}

#[inline(never)]
fn typing_next(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Next(h) = expr else {
        unreachable!("typing_next: called on a non-matching expression")
    };
    let mut errors = Vec::new();
    if !context.is_in_loop() {
        errors.push(TypRError::Type(TypeError::LoopControlOutsideLoop(
            "next".to_string(),
            h.clone(),
        )));
    }
    TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone()).with_errors(errors)
}

#[inline(never)]
fn typing_loop(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Loop { body, help_data: h, .. } = expr else {
        unreachable!("typing_loop: called on a non-matching expression")
    };
    let tc = typing(&context.clone().set_in_loop(true), body);
    TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone()).with_errors(tc.errors)
}

#[inline(never)]
fn typing_boolean_operator(context: &Context, expr: &Lang) -> TypeContext {
    let (Lang::Operator {
        operator: Op::And(_),
        rhs: e1,
        lhs: e2,
        ..
    }
    | Lang::Operator {
        operator: Op::Or(_),
        rhs: e1,
        lhs: e2,
        ..
    }) = expr
    else {
        unreachable!("typing_boolean_operator: called on a non-matching expression")
    };
    let tc1 = typing(context, e1);
    let tc2 = typing(context, e2);
    let mut errors = tc1.errors;
    errors.extend(tc2.errors);

    // O2 (audit_type_checking.md): reduce before checking booleanness so
    // an alias to `bool` (`type Flag <- bool;`) is accepted.
    if reduce_type(context, &tc1.value).is_boolean() && reduce_type(context, &tc2.value).is_boolean() {
        TypeContext::new(builder::boolean_type(), expr.clone(), context.clone()).with_errors(errors)
    } else {
        errors.push(TypRError::Type(TypeError::WrongExpression(expr.get_help_data())));
        TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
    }
}

#[inline(never)]
fn typing_comparison(context: &Context, expr: &Lang) -> TypeContext {
    let (Lang::Operator {
        operator: Op::Eq(_),
        rhs: e1,
        lhs: e2,
        ..
    }
    | Lang::Operator {
        operator: Op::NotEq(_),
        rhs: e1,
        lhs: e2,
        ..
    }
    | Lang::Operator {
        operator: Op::LesserOrEqual(_),
        rhs: e1,
        lhs: e2,
        ..
    }
    | Lang::Operator {
        operator: Op::GreaterOrEqual(_),
        rhs: e1,
        lhs: e2,
        ..
    }
    | Lang::Operator {
        operator: Op::GreaterThan(_),
        rhs: e1,
        lhs: e2,
        ..
    }
    | Lang::Operator {
        operator: Op::LesserThan(_),
        rhs: e1,
        lhs: e2,
        ..
    }) = expr
    else {
        unreachable!("typing_comparison: called on a non-matching expression")
    };
    let tc1 = typing(context, e1);
    let tc2 = typing(context, e2);
    let mut errors = tc1.errors;
    errors.extend(tc2.errors);

    // O1 (audit_type_checking.md): raw `Type` equality is too strict for
    // a comparison operator — an alias compared to its own underlying
    // type (`type Meters <- int; m == 5`) or an int compared to a num
    // (`1 < 1.5`) are both legitimate comparisons, not type errors.
    // Reduce both sides first, then accept exact (reduced) equality, a
    // numeric int/num mix, or either side being a subtype of the other
    // (covers e.g. a record alias vs. its structural literal).
    // Two different literals are compared as their base type (cases/0247).
    let reduced1 = reduce_type(context, &tc1.value).generalize();
    let reduced2 = reduce_type(context, &tc2.value).generalize();
    // R has no comparison for records, tags and functions: such operands need a
    // definition of the operator, typed like a call to `+` (cases/0240).
    // A test against `null` or `NA` stays a plain comparison.
    let absent = |t: &Type| matches!(t, Type::Null(_) | Type::NA(_));
    if !absent(&reduced1) && !absent(&reduced2) {
        let Lang::Operator { operator, .. } = expr else {
            unreachable!("typing_comparison: called on a non-matching expression")
        };
        let op = operator.to_string();
        let operand = if needs_comparison_definition(context, &reduced1, &op) {
            Some(&tc1.value)
        } else if needs_comparison_definition(context, &reduced2, &op) {
            Some(&tc2.value)
        } else {
            None
        };
        if let Some(operand) = operand {
            return typing_defined_comparison(context, expr, operand, errors);
        }
    }
    // R compares element-wise: `v > 2` is a vector of booleans as long
    // as `v`, and a vector may be compared to a scalar of its element
    // type (refined_types_plan.md, phase 7 — `v[v > 2]`).
    if let Some(shape) = vectorized_comparison(context, &reduced1, &reduced2) {
        return TypeContext::new(shape, expr.clone(), context.clone()).with_errors(errors);
    }
    let both_numeric = matches!(reduced1, Type::Integer(_, _) | Type::Number(_, _))
        && matches!(reduced2, Type::Integer(_, _) | Type::Number(_, _));
    let comparable = reduced1 == reduced2
        || both_numeric
        || reduced1.is_subtype(&reduced2, context).0
        || reduced2.is_subtype(&reduced1, context).0;

    if comparable {
        TypeContext::new(builder::boolean_type(), expr.clone(), context.clone()).with_errors(errors)
    } else {
        errors.push(TypRError::Type(TypeError::WrongExpression(expr.get_help_data())));
        TypeContext::new(builder::boolean_type(), expr.clone(), context.clone()).with_errors(errors)
    }
}

/// Whether R may refuse to apply the comparison `op` to values of the (reduced)
/// type `t`, or to its elements when `t` is a vector. A data frame has its own
/// comparison in R. A generic of the current function may be a record: only a
/// bound that declares the operator makes it comparable (cases/0246).
fn needs_comparison_definition(context: &Context, t: &Type, op: &str) -> bool {
    match t {
        Type::Generic(name, _) if is_rigid_name(name) => match context.get_interface_constraint(name) {
            Some(Type::Vec(VecType::DataFrame, ..)) => false,
            Some(bound) => !declares_method(context, bound, op),
            None => true,
        },
        Type::Record(..) | Type::Tag(..) | Type::Function(..) => true,
        Type::Exact(inner, _) | Type::Refined(inner, _, _) => needs_comparison_definition(context, inner, op),
        Type::Vec(kind, _, elem, _) if *kind != VecType::DataFrame => {
            needs_comparison_definition(context, &reduce_type(context, elem), op)
        }
        Type::Operator(TypeOperator::Union, left, right, _) => {
            needs_comparison_definition(context, &reduce_type(context, left), op)
                || needs_comparison_definition(context, &reduce_type(context, right), op)
        }
        _ => false,
    }
}

/// Whether the interface bound `bound`, or a member of it when it is composed
/// with `&`, declares the method `name`.
fn declares_method(context: &Context, bound: &Type, name: &str) -> bool {
    match reduce_type(context, bound) {
        Type::Interface(methods, _) => methods
            .iter()
            .any(|method| method.get_argument_str().trim_matches('`') == name),
        Type::Operator(TypeOperator::Intersection, left, right, _) => {
            declares_method(context, &left, name) || declares_method(context, &right, name)
        }
        _ => false,
    }
}

/// Types a comparison through the functions that define its operator.
/// `operand` is the type that needs a definition; `operand_errors` are the
/// errors of the operands, already typed.
#[inline(never)]
fn typing_defined_comparison(
    context: &Context,
    expr: &Lang,
    operand: &Type,
    operand_errors: Vec<TypRError>,
) -> TypeContext {
    let Lang::Operator { operator, .. } = expr else {
        unreachable!("typing_defined_comparison: called on a non-matching expression")
    };
    if !context.get_functions_from_name(&format!("`{operator}`")).is_empty() {
        return typing_operator_call(context, expr);
    }
    let mut errors = operand_errors;
    errors.push(TypRError::type_error(TypeError::OperatorNotDefined(
        operator.to_string(),
        // A rigid name is internal: the message does not show it.
        Some(operand)
            .filter(|t| !matches!(t, Type::Generic(name, _) if is_rigid_name(name)))
            .map(|t| t.pretty()),
        expr.get_help_data(),
    )));
    TypeContext::new(builder::boolean_type(), expr.clone(), context.clone()).with_errors(errors)
}

#[inline(never)]
fn typing_operator_call(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Operator {
        operator: op,
        rhs: e1,
        lhs: e2,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_operator_call: called on a non-matching expression")
    };
    if let Op::Custom(name, _) = op {
        let stored = format!("`{name}`");
        if let Some(written) = symbolic_operator_of(name) {
            let defined = context.variables().any(|(v, _)| v.get_name() == stored)
                || !context.get_functions_from_name(&stored).is_empty();
            if !defined {
                return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![
                    TypRError::type_error(TypeError::OperatorNotDefined(written.to_string(), None, h.clone())),
                ]);
            }
        }
    }
    let var_exp = Var::from_name(&format!("`{}`", op))
        .set_help_data(e1.get_help_data())
        .to_language();
    let fun_app = Lang::FunctionApp {
        identifier: Box::new(var_exp),
        arguments: vec![(**e1).clone(), (**e2).clone()],
        help_data: h.clone(),
    };
    typing(context, &fun_app)
}

#[inline(never)]
fn typing_lines(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Lines {
        value: exprs,
        help_data: _h,
    } = expr
    else {
        unreachable!("typing_lines: called on a non-matching expression")
    };
    if exprs.len() == 1 {
        let res = exprs.clone().pop().unwrap();
        let tc = typing(context, &res);
        let (typ, langs, errors) = (tc.value, tc.lang, tc.errors);
        TypeContext::new(
            typ.clone(),
            langs.clone(),
            tc.context
                .clone()
                .push_var_type(Var::from("_out"), typ.clone(), &tc.context),
        )
        .with_errors(errors)
    } else if exprs.is_empty() {
        TypeContext::new(builder::unknown_function_type(), expr.clone(), context.clone())
    } else {
        let context2 = context.clone();
        let mut exprs2 = exprs.clone();
        let exp = exprs2.pop().unwrap();
        let mut all_errors = Vec::new();
        // `exprs2` (not `exprs`): the last statement was already
        // popped off into `exp` and is typed separately below via
        // `final_tc` — folding over the un-popped `exprs` here used
        // to type it a *second* time too, silently duplicating every
        // error it raised (found via audit_type_checking.md Phase 6
        // diagnostic-wording snapshots: `.Blue`-variant match errors
        // came out twice for a two-statement program).
        let in_return_position = context2.is_return_position();
        let new_context = exprs2.iter().fold(context2.set_return_position(false), |ctx, expr| {
            let tc = typing(&ctx, expr);
            all_errors.extend(tc.errors);
            tc.context
        });
        let final_tc = typing(&new_context.set_return_position(in_return_position), &exp);
        all_errors.extend(final_tc.errors);
        TypeContext::new(final_tc.value, final_tc.lang, final_tc.context).with_errors(all_errors)
    }
}

#[inline(never)]
fn typing_tag(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Tag {
        name,
        value: tag_expr,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_tag: called on a non-matching expression")
    };
    let tc = typing(context, tag_expr);
    TypeContext::new(
        Type::Tag(name.clone(), Box::new(tc.value.clone()), h.clone()),
        expr.clone(),
        tc.context,
    )
    .with_errors(tc.errors)
}

#[inline(never)]
fn typing_if(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::If {
        condition: cond,
        if_block: true_branch,
        else_block: false_branch,
        help_data: _h,
    } = expr
    else {
        unreachable!("typing_if: called on a non-matching expression")
    };
    let cond_tc = typing(&context.clone().set_return_position(false), cond);
    let mut errors = cond_tc.errors;

    if reduce_type(context, &cond_tc.value).is_boolean() {
        let true_tc = typing(&narrowing::narrow(context, cond, true), true_branch);
        let false_tc = typing(&narrowing::narrow(context, cond, false), false_branch);
        errors.extend(true_tc.errors);
        errors.extend(false_tc.errors);

        // C4 (audit_type_checking.md): raw `Type` equality collapsed
        // an if/else union only when both branches were the exact
        // same `Type` value — a record alias (`Point`) and its own
        // structural literal (`list{x:int,y:int}`) are equal *after*
        // reduction but not before, so they used to produce a
        // spurious `Point | Record` instead of collapsing to one
        // type. Reduce both sides first and also collapse when
        // either is a subtype of the other (covers e.g. returning
        // either a narrower record or its wider structural form).
        let reduced_true = reduce_type(context, &true_tc.value);
        let reduced_false = reduce_type(context, &false_tc.value);
        let collapses = reduced_true == reduced_false
            || reduced_false.is_subtype(&reduced_true, context).0
            || reduced_true.is_subtype(&reduced_false, context).0;
        let result_type = if false_tc.value.is_empty() || collapses {
            true_tc.value
        } else {
            builder::union_type(&[true_tc.value, false_tc.value])
        };
        let context = context
            .clone()
            .absorb_obligations(&true_tc.context)
            .absorb_obligations(&false_tc.context);
        TypeContext::new(result_type, expr.clone(), context).with_errors(errors)
    } else {
        errors.push(TypRError::Type(TypeError::WrongExpression(cond.get_help_data())));
        TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
    }
}

#[inline(never)]
fn typing_list(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::List {
        value: fields,
        spreads,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_list: called on a non-matching expression")
    };
    let type_contexts: Vec<_> = fields
        .iter()
        .map(|arg_val: &ArgumentValue| typing(context, &arg_val.get_value()))
        .collect();
    let mut errors: Vec<TypRError> = type_contexts.iter().flat_map(|tc| tc.errors.clone()).collect();
    let field_types: Vec<ArgumentType> = fields
        .iter()
        .zip(type_contexts.iter())
        .map(|(arg_val, tc)| (arg_val.get_argument(), tc.value.clone()).into())
        .collect();

    if spreads.is_empty() {
        return TypeContext::new(
            Type::Record(field_types.into_iter().collect(), h.clone()),
            expr.clone(),
            context.clone(),
        )
        .with_errors(errors);
    }

    // A single bare spread with no override (`{ ...x }`) keeps x's
    // exact type (alias included): see spread_operator2.md §4.1, and
    // it lets the transpiler emit `x` directly (§6.3).
    if spreads.len() == 1 && fields.is_empty() {
        let tc = typing(context, &spreads[0]);
        errors.extend(tc.errors);
        return TypeContext::new(tc.value, expr.clone(), context.clone()).with_errors(errors);
    }

    // Several spreads merge sequentially (later wins on overlap, §4.3),
    // then explicit fields are applied as the final override (§3.1/§4.2).
    // A spread source whose type is a record-kinded generic (`%T`)
    // can't be expanded field-by-field (its fields aren't known
    // statically) but is guaranteed record-shaped by its kind
    // constraint, so it's folded into the result as an `Intersection`
    // component instead of being rejected as a type error.
    let mut merged: Vec<ArgumentType> = Vec::new();
    let mut unresolved: Vec<Type> = Vec::new();
    // `list(...x, f = v)` with `x: A`, `A` a rigid bounded by a record
    // (record_bound_generics RFC): the copy is still an `A` when every
    // override stays inside the bound.
    let mut rigid_spread: Option<(Type, Vec<ArgumentType>)> = None;
    for spread_expr in spreads {
        let tc = typing(context, spread_expr);
        errors.extend(tc.errors);
        if let Type::Generic(name, _) = &tc.value {
            if context.is_rigid_constrained(name) {
                if let Some(bound_fields) = facets::record_facet(context, &tc.value) {
                    let bound_fields: Vec<ArgumentType> = bound_fields.into_iter().collect();
                    merged = merge_record_fields_override(&merged, &bound_fields);
                    rigid_spread = Some((tc.value.clone(), bound_fields));
                    continue;
                }
            }
        }
        match tc.value.reduce(context) {
            Type::Record(spread_fields, _) => {
                merged = merge_record_fields_override(&merged, &spread_fields.into_iter().collect::<Vec<_>>());
            }
            kinded @ Type::KindedGen(Kind::Record, _, _) => {
                unresolved.push(kinded);
            }
            _ => {
                errors.push(TypRError::Type(TypeError::SpreadNonRecord(
                    field_access::display_with_reduction(context, &tc.value),
                    spread_expr.get_help_data(),
                )));
            }
        }
    }
    merged = merge_record_fields_override(&merged, &field_types);

    if let (Some((rigid, bound_fields)), 1, true) = (&rigid_spread, spreads.len(), unresolved.is_empty()) {
        let stays_in_bound = field_types.iter().all(|ft| {
            bound_fields.iter().any(|bf| {
                bf.get_argument_str() == ft.get_argument_str()
                    && ft.get_type().reduce_and_subtype(&bf.get_type(), context).0
            })
        });
        if stays_in_bound {
            return TypeContext::new(rigid.clone(), expr.clone(), context.clone()).with_errors(errors);
        }
    }

    let result_type = if unresolved.is_empty() {
        Type::Record(merged.into_iter().collect(), h.clone())
    } else {
        let mut parts = unresolved.into_iter();
        let mut combined = parts.next().expect("checked non-empty above");
        for t in parts {
            combined = Type::Operator(TypeOperator::Intersection, Box::new(combined), Box::new(t), h.clone());
        }
        if !merged.is_empty() {
            combined = Type::Operator(
                TypeOperator::Intersection,
                Box::new(combined),
                Box::new(Type::Record(merged.into_iter().collect(), h.clone())),
                h.clone(),
            );
        }
        combined
    };

    TypeContext::new(result_type, expr.clone(), context.clone()).with_errors(errors)
}

#[inline(never)]
fn typing_dataframe(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::DataFrame {
        value: fields,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_dataframe: called on a non-matching expression")
    };
    let type_contexts: Vec<_> = fields
        .iter()
        .map(|arg_val: &ArgumentValue| typing(context, &arg_val.get_value()))
        .collect();
    let mut errors: Vec<TypRError> = type_contexts.iter().flat_map(|tc| tc.errors.clone()).collect();
    // A column is stored by its element type, as `df[N]{a: int}`
    // writes it: the row count lives once, in the dataframe's index.
    // Storing the column's `[N, int]` made a constructed dataframe
    // unassignable to its own annotation (case 0089).
    let field_types = fields
        .iter()
        .zip(type_contexts.iter())
        .map(|(arg_val, tc)| (arg_val.get_argument(), field_access::column_element_type(&tc.value)).into())
        .collect();

    // D1 (audit_type_checking.md): every column must be vector-shaped,
    // and columns with a statically known length must all agree.
    let mut known_length: Option<(String, i32)> = None;
    let mut index = builder::any_type();
    for (arg_val, tc) in fields.iter().zip(type_contexts.iter()) {
        let name = arg_val.get_argument();
        match &tc.value {
            col @ Type::Vec(..) => {
                let idx = col.vec_length().unwrap_or_else(builder::any_type);
                if fields.first().map(|f| f.get_argument()) == Some(name.clone()) {
                    index = idx.clone();
                }
                if let Type::Integer(Tint::Val(len), _) = &idx {
                    match &known_length {
                        None => known_length = Some((name.clone(), *len)),
                        Some((first_name, first_len)) if first_len != len => {
                            errors.push(TypRError::Type(TypeError::DataFrameColumnLengthMismatch(
                                first_name.clone(),
                                *first_len,
                                name.clone(),
                                *len,
                                h.clone(),
                            )));
                        }
                        _ => {}
                    }
                }
            }
            other => {
                errors.push(TypRError::Type(TypeError::DataFrameColumnNotVector(
                    name,
                    other.clone(),
                    h.clone(),
                )));
            }
        }
    }

    TypeContext::new(
        Type::vec(
            VecType::DataFrame,
            index,
            Type::Record(field_types, h.clone()),
            h.clone(),
        ),
        expr.clone(),
        context.clone(),
    )
    .with_errors(errors)
}

#[inline(never)]
fn typing_array_indexing(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::ArrayIndexing {
        identifier: arr_exp,
        indexing: index,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_array_indexing: called on a non-matching expression")
    };
    let tc = typing(context, arr_exp);
    let mut errors = tc.errors;
    // `[T] & length(> 0)` is indexed like `[T]`: a refinement only
    // constrains the value, it does not change its shape.
    let typ1 = match reduce_type(context, &tc.value) {
        refined @ Type::Refined(..) => refined.unrefined().clone(),
        // Same for a folded `length(> 0)`: a property, not a shape.
        ranged @ Type::Vec(_, _, _, _) if matches!(&ranged, Type::Vec(_, l, _, _) if l.as_proper_range().is_some()) => {
            ranged.without_length_range()
        }
        _ => tc.value,
    };

    // Scalar indexing on a Tuple: list(a, b, c)[2] → element type at position 2
    if let Type::Tuple(types, _) = &typ1 {
        let scalar_idx = index.get_members_if_array().and_then(|members| {
            if members.len() == 1 {
                if let Lang::Integer { value: i, .. } = &members[0] {
                    Some(*i)
                } else {
                    None
                }
            } else {
                None
            }
        });
        if let Some(i) = scalar_idx {
            let i = i as usize;
            return if i >= 1 && i <= types.len() {
                TypeContext::new(types[i - 1].clone(), expr.clone(), context.clone()).with_errors(errors)
            } else {
                errors.push(TypRError::Type(TypeError::WrongIndexing(
                    typ1.clone(),
                    builder::integer_type(i as i32),
                )));
                TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
            };
        }
    }

    // v[-n] means "count from the end": v[-1] = last, v[-2] = second-to-last, etc.
    let negative_idx = index.get_members_if_array().and_then(|members| {
        if members.len() == 1 {
            if let Lang::Integer { value: i, .. } = &members[0] {
                if *i < 0 {
                    Some(*i)
                } else {
                    None
                }
            } else {
                None
            }
        } else {
            None
        }
    });
    if negative_idx.is_some() {
        let element_type = match &typ1 {
            Type::Vec(_, _, t2, _) => *t2.clone(),
            _ => builder::any_type(),
        };
        return TypeContext::new(element_type, expr.clone(), context.clone()).with_errors(errors);
    }

    // `v[1:3]` / `v[mask]` on a one-dimensional vector selects a
    // sub-vector, not an element (refined_types_plan.md, phase 7). The
    // result keeps the element type; its length is known only when the
    // index is a literal range (`a:b`) — `mask` selections give `[int]`.
    if let (Type::Vec(_, _, elem, _), Some([member])) = (&typ1, index.get_members_if_array().as_deref()) {
        let dynamic = !matches!(member, Lang::Integer { .. } | Lang::Array { .. } | Lang::Vector { .. });
        if dynamic && !matches!(**elem, Type::Vec(..)) {
            let idx_tc = typing(context, member);
            let idx_type = reduce_type(context, &idx_tc.value);
            if let (Type::Vec(_, _, ie, _), Some(n)) = (&idx_type, idx_type.vec_length()) {
                let len = match reduce_type(context, ie) {
                    Type::Integer(..) => {
                        Some(literal_range_len(member).map_or_else(|| n.clone(), builder::integer_type))
                    }
                    Type::Boolean(..) => Some(builder::any_type()),
                    _ => None,
                };
                if let Some(len) = len {
                    let len = if matches!(len, Type::Integer(Tint::Val(_), _) | Type::Any(_)) {
                        len
                    } else {
                        builder::any_type()
                    };
                    errors.extend(idx_tc.errors);
                    let typ2 = typ1.with_vec_length(len);
                    return TypeContext::new(typ2, expr.clone(), context.clone()).with_errors(errors);
                }
            }
        }
    }

    let args_target = typ1.clone().linearize();

    match index.get_members_if_array() {
        Some(members) => {
            // I2 (audit_type_checking.md): `Lang::len()` only knows
            // Integer/Array/Vector shapes and panics on anything else
            // — a dynamic index (`v[i]`, `v[f(x)]`, …) used to crash
            // the whole compiler here instead of being type-checked.
            // Type-check non-literal members and require `int`; the
            // size-probe machinery below only needs *some*
            // `Type::Integer`, so a dynamic index degrades to
            // `Tint::Unknown` (skipping the static bounds check for
            // that dimension, since its value isn't known at
            // compile time) rather than a concrete `Val`.
            let args_index: Vec<_> = members
                .iter()
                .map(|x| match x {
                    Lang::Integer { .. } | Lang::Array { .. } | Lang::Vector { .. } => {
                        builder::integer_type(x.len()).set_help_data(x.clone().into())
                    }
                    _ => {
                        let idx_tc = typing(context, x);
                        errors.extend(idx_tc.errors);
                        if !matches!(reduce_type(context, &idx_tc.value), Type::Integer(_, _)) {
                            errors.push(TypRError::Type(TypeError::WrongIndexing(
                                typ1.clone(),
                                idx_tc.value.clone(),
                            )));
                        }
                        builder::integer_type_default().set_help_data(x.clone().into())
                    }
                })
                .collect();
            let is_indexable = args_target
                .iter()
                .zip(args_index.iter())
                .all(|(target, idx)| idx <= target);
            // I3 (audit_type_checking.md): `Type::to_array2(args_index)`
            // rebuilt the result type from the *index* values (always
            // ending in a hardcoded `int`), never from `typ1`'s real
            // element type. `args_target` is `[dim1, .., dimN, base]`
            // (via `linearize`); once the index covers every real
            // dimension, the result is that real `base`, not a shape
            // derived from how the index was written. A partial index
            // (fewer members than dimensions) still yields a sub-array
            // over the untouched trailing dimensions.
            let typ2 = if args_index.len() >= args_target.len().saturating_sub(1) {
                args_target.last().cloned().unwrap_or_else(builder::any_type)
            } else {
                Type::from_linear(args_target[args_index.len()..].to_vec())
            }
            .set_help_data((**arr_exp).clone().into());

            if is_indexable {
                TypeContext::new(typ2, expr.clone(), context.clone()).with_errors(errors)
            } else {
                errors.push(TypRError::Type(TypeError::WrongIndexing(typ1, typ2.clone())));
                TypeContext::new(typ2, expr.clone(), context.clone()).with_errors(errors)
            }
        }
        None => {
            errors.push(TypRError::Type(TypeError::WrongExpression(h.clone())));
            TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
        }
    }
}

#[inline(never)]
fn typing_variable(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Variable { .. } = expr else {
        unreachable!("typing_variable: called on a non-matching expression")
    };
    let old_var = Var::try_from(expr.clone()).unwrap();
    let var = context.get_true_variable(&old_var);
    let tc: TypeContext = context
        .get_type_from_existing_variable(var)
        .with_lang(expr, context)
        .into();
    if context.get_type_from_variable(&old_var).is_err() {
        // Resolvable to a member of a module in scope that was never
        // `use`d: point the error at the fix instead of letting it
        // surface later as a confusing downstream type mismatch (see
        // AliasNotImported for the same idea applied to type aliases).
        if let Some((module_name, is_public)) = context.find_variable_source_module(&old_var.get_name()) {
            return tc.with_errors(vec![TypRError::Type(TypeError::VariableNotImported(
                old_var.get_name(),
                module_name,
                is_public,
                old_var.get_help_data(),
            ))]);
        }
        // Genuinely undefined (S1/audit_type_checking.md): no
        // declaration anywhere in scope, and not an unimported module
        // member either. `get_type_from_variable` already accounts
        // for the preloaded untyped-R/JS-builtin placeholders (they
        // sit in `variables` too), so this only fires for names that
        // were never registered at all.
        return tc.with_errors(vec![TypRError::Type(TypeError::UndefinedVariable(expr.clone()))]);
    }
    match validate_forced_dispatch(context, &old_var) {
        Some(err) => tc.with_errors(vec![err]),
        None => tc,
    }
}

#[inline(never)]
fn typing_tuple(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Tuple {
        value: elements,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_tuple: called on a non-matching expression")
    };
    let tcs: Vec<_> = elements.iter().map(|x| typing(context, x)).collect();
    let errors: Vec<TypRError> = tcs.iter().flat_map(|tc| tc.errors.clone()).collect();
    let types: Vec<_> = tcs.iter().map(|tc| tc.value.clone()).collect();
    TypeContext::new(Type::Tuple(types, h.clone()), expr.clone(), context.clone()).with_errors(errors)
}

#[inline(never)]
fn typing_r_function(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::RFunction {
        parameters,
        help_data: h,
        ..
    } = expr
    else {
        unreachable!("typing_r_function: called on a non-matching expression")
    };
    // RFC 0028: an untyped R function is callable, checked on arity
    // only. `parameters.len()` is the literal count of parsed bare
    // names — `Lang::RFunction` has no default values and no `...`
    // today, so there is nothing else to special-case here.
    let params: Vec<ArgumentType> = parameters
        .iter()
        .enumerate()
        .map(|(i, _)| ArgumentType::new(&format!("_{}", i), &builder::any_type()))
        .collect();
    let func_type = Type::Function(params, Box::default(), h.clone());
    TypeContext::new(func_type, expr.clone(), context.clone())
}

#[inline(never)]
fn typing_extern_block(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::ExternBlock {
        parameters: params,
        return_type: ret_ty,
        help_data: h,
        ..
    } = expr
    else {
        unreachable!("typing_extern_block: called on a non-matching expression")
    };
    let func_type = Type::Function(params.clone(), Box::new(ret_ty.clone()), h.clone());
    TypeContext::new(func_type, expr.clone(), context.clone())
}

#[inline(never)]
fn typing_for_loop(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::ForLoop {
        identifier: var,
        expression: iter,
        body,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_for_loop: called on a non-matching expression")
    };
    let iter_tc = typing(context, iter);
    let mut errors = iter_tc.errors;

    // A type is *iterable* if it can be materialised into an array `[T]`.
    // Three cases:
    //   - concrete array (`τ.to_array()` succeeds): iterate natively, the
    //     iterable expression is emitted as-is (`as_vec` elision).
    //   - any other type: it is iterable iff `as_vec(it)` type-checks to an
    //     array `[T]`. The loop is then desugared to `for (x in as_vec(it))`.
    //   - Record (named or anonymous): iterate natively; element type is the
    //     union of all field types. R's list is natively iterable, no conversion.
    let resolved = match iter_tc.value.to_array() {
        Some(arr) => Some((arr.base_type, (**iter).clone())),
        None => {
            let as_vec_call = Lang::FunctionApp {
                identifier: Box::new(Var::from_name("as_vec").set_help_data(h.clone()).to_language()),
                arguments: vec![iter_tc.lang.clone()],
                help_data: h.clone(),
            };
            typing(context, &as_vec_call)
                .value
                .to_array()
                .map(|arr| (arr.base_type, as_vec_call))
                .or_else(|| {
                    let record_fields = match &iter_tc.value {
                        Type::Record(fields, _) => Some(fields.clone()),
                        Type::Alias(name, _, _, _) => {
                            context.aliases().find(|(var, _)| &var.name == name).and_then(|(_, t)| {
                                if let Type::Record(fields, _) = t {
                                    Some(fields.clone())
                                } else {
                                    None
                                }
                            })
                        }
                        _ => None,
                    };
                    record_fields.map(|fields| {
                        let types: Vec<Type> = fields.iter().map(|f| f.get_type()).collect();
                        let element_type = builder::union_type(&types);
                        (element_type, iter_tc.lang.clone())
                    })
                })
        }
    };

    match resolved {
        Some((base_type, iter_expr)) => {
            // The iterable implements `Iterable<T>`: bind `x : T` in the
            // block scope (T = element type) and type-check the body.
            let body_context = context
                .clone()
                .push_var_type(var.clone().set_type(base_type.clone()), base_type.clone(), context)
                .set_in_loop(true);
            let body_tc = typing(&body_context, body);
            errors.extend(body_tc.errors);
            let new_for = Lang::ForLoop {
                identifier: var.clone(),
                expression: Box::new(iter_expr),
                body: body.clone(),
                help_data: h.clone(),
            };
            TypeContext::new(Type::Empty(h.clone()), new_for, context.clone()).with_errors(errors)
        }
        None => {
            // `it` is not of a type implementing `Iterable<T>`: typing error,
            // no coercion.
            errors.push(TypRError::Type(TypeError::WrongExpression(h.clone())));
            TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone()).with_errors(errors)
        }
    }
}

#[inline(never)]
fn typing_not(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Not {
        value: not_exp,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_not: called on a non-matching expression")
    };
    let tc = typing(context, not_exp);
    let mut errors = tc.errors;

    match reduce_type(context, &tc.value) {
        Type::Boolean(_, _) => TypeContext::new(
            Type::Boolean(crate::components::r#type::tbool::Tbool::Unknown, h.clone()),
            expr.clone(),
            context.clone(),
        )
        .with_errors(errors),
        _ => {
            errors.push(TypRError::Type(TypeError::WrongExpression(not_exp.get_help_data())));
            TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors)
        }
    }
}

#[inline(never)]
fn typing_js_block(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::JSBlock(body, _, h) = expr else {
        unreachable!("typing_js_block: called on a non-matching expression")
    };
    let js_context = Context::default().set_target_language(Target::JS);
    let _ = typing(&js_context, body).context;
    //TODO add js subcontext
    let (new_context, id) = (context.clone(), 0); //.add_js_subcontext(js_context);
    let new_expr = Lang::JSBlock(body.clone(), id, h.clone());
    builder::character_type_default()
        .with_lang(&new_expr, &new_context)
        .into()
}

#[inline(never)]
fn typing_return(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Return { value: exp, .. } = expr else {
        unreachable!("typing_return: called on a non-matching expression")
    };
    let tc = typing(&context.clone().set_return_position(true), exp);
    // C1 (audit_type_checking.md): an early `return` used to be typed
    // but never unified with the enclosing function's declared return
    // type — only the trailing expression was checked in `function()`.
    // `expected_return_type` is only `Some` while typing a function
    // body (set in `function()`), so a `return` used outside of one
    // (parse-error territory already, but defensive) is left alone.
    let mut errors = tc.errors;
    if let Some(expected) = context.get_expected_return_type() {
        let written = match &expected {
            Type::Generic(name, _) => context
                .get_interface_constraint(name)
                .cloned()
                .unwrap_or(expected.clone()),
            other => other.clone(),
        };
        if let Some(error) = check_return(exp, &tc.value, &expected, &written, context) {
            errors.push(error);
        }
    }
    TypeContext::new(tc.value, tc.lang, tc.context).with_errors(errors)
}

#[inline(never)]
fn typing_lambda(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Lambda {
        parameters: params,
        body,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_lambda: called on a non-matching expression")
    };
    let fresh_param_types: Vec<Type> = params
        .iter()
        .enumerate()
        .map(|(i, _)| Type::Generic(format!("T{}", i), HelpData::default()))
        .collect();
    let sub_context = params.iter().zip(fresh_param_types.iter()).fold(
        context.clone(),
        |ctx: Context, (param, typ): (&Lang, &Type)| match Var::from_language(param.clone()) {
            Some(var) => ctx.clone().push_var_type(var, typ.clone(), &ctx),
            None => ctx,
        },
    );
    // `Self:{ ... }` (generic_constructor.md §4.1): bind `Self` to
    // the lambda's first parameter type for the duration of typing
    // its body.
    let sub_context = match fresh_param_types.first() {
        Some(first_type) => sub_context.set_self_type(Some(first_type.clone())),
        None => sub_context,
    };
    let body_tc = typing(&sub_context, body);
    let fresh_arg_types: Vec<ArgumentType> = fresh_param_types
        .iter()
        .enumerate()
        .map(|(i, typ)| {
            let arg_name = crate::components::r#type::generate_arg(i);
            ArgumentType::new(&arg_name, typ)
        })
        .collect();
    let func_type = Type::Function(fresh_arg_types, Box::new(body_tc.value.clone()), h.clone());
    // Don't propagate errors from the initial lambda typing:
    // the body will be re-typed after specialization in apply_from_variable
    // with concrete types substituted for the fresh type variables.
    TypeContext::new(func_type, expr.clone(), context.clone())
}

#[inline(never)]
fn typing_use_module(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::UseModule {
        module_path,
        selector,
        help_data,
    } = expr
    else {
        unreachable!("typing_use_module: called on a non-matching expression")
    };
    use crate::components::language::use_lang::UseSelector;
    let mut errors = Vec::new();
    let mut new_context = context.clone();

    if module_path.is_empty() {
        return TypeContext::new(builder::empty_type(), expr.clone(), context.clone());
    }

    // Cycle detection: prevent importing from a module whose body is
    // currently being type-checked (i.e. is on the call stack).
    let root_module_name = &module_path[0];
    if context.is_module_in_progress(root_module_name) {
        errors.push(TypRError::Type(TypeError::CircularModuleDependency {
            module_name: root_module_name.clone(),
            help_data: help_data.clone(),
        }));
        return TypeContext::new(builder::empty_type(), expr.clone(), context.clone()).with_errors(errors);
    }

    // Resolve first segment of path in context.
    // Check the processed-module cache first for a fast path.
    let module_var = Var::from_name(&module_path[0]);
    let root_type = if let Some(cached) = context.get_processed_module(root_module_name) {
        cached.clone()
    } else {
        match context.get_type_from_variable(&module_var) {
            Ok(t) => t,
            Err(_) => {
                errors.push(TypRError::Type(TypeError::UndefinedVariable(Lang::Variable {
                    name: module_path[0].clone(),
                    is_opaque: false,
                    related_type: builder::any_type(),
                    help_data: help_data.clone(),
                })));
                return TypeContext::new(builder::empty_type(), expr.clone(), context.clone()).with_errors(errors);
            }
        }
    };
    // Navigate nested path segments
    let mut current_type = root_type;
    for segment in module_path.iter().skip(1) {
        match current_type.clone().to_module_type() {
            Ok(mt) => match mt.get_type_from_name(segment) {
                Ok(t) => current_type = t,
                Err(_) => {
                    errors.push(TypRError::Type(TypeError::UndefinedVariable(Lang::Variable {
                        name: segment.clone(),
                        is_opaque: false,
                        related_type: builder::any_type(),
                        help_data: help_data.clone(),
                    })));
                    return TypeContext::new(builder::empty_type(), expr.clone(), context.clone()).with_errors(errors);
                }
            },
            Err(_) => {
                errors.push(TypRError::Type(TypeError::UndefinedVariable(Lang::Variable {
                    name: segment.clone(),
                    is_opaque: false,
                    related_type: builder::any_type(),
                    help_data: help_data.clone(),
                })));
                return TypeContext::new(builder::empty_type(), expr.clone(), context.clone()).with_errors(errors);
            }
        }
    }

    let mod_type = match current_type.to_module_type() {
        Ok(mt) => mt,
        Err(_) => {
            errors.push(TypRError::Type(TypeError::UndefinedVariable(Lang::Variable {
                name: module_path.last().cloned().unwrap_or_default(),
                is_opaque: false,
                related_type: builder::any_type(),
                help_data: help_data.clone(),
            })));
            return TypeContext::new(builder::empty_type(), expr.clone(), context.clone()).with_errors(errors);
        }
    };

    // Track names imported in this directive to detect intra-directive conflicts
    let mut imported_names: std::collections::HashSet<String> = std::collections::HashSet::new();

    match selector {
        UseSelector::Wildcard => {
            for member in mod_type.get_public_members() {
                let local_name = member.get_argument_str();
                let member_type = member.get_type();
                // Conflict with local declaration. Untyped stdlib placeholders
                // (e.g. R's base `Position`/`Reduce`/...) are preloaded as
                // `(Any, UnknownFunction)` in every context so calling them never
                // errors as undefined; they must not count as a real conflict when
                // a user type/function happens to share that name. Same-named
                // function overloads dispatching on different first-parameter
                // types are also not a real conflict (see `has_real_conflict`).
                if has_real_conflict(context, &local_name, &member_type) {
                    errors.push(TypRError::Type(TypeError::ImmutableVariable(
                        Var::from_name(&local_name),
                        Var::from_name(&local_name),
                    )));
                } else {
                    new_context = new_context.clone().push_var_type(
                        Var::from_name(&local_name),
                        member_type.clone(),
                        &new_context,
                    );
                    if member_type.is_function() {
                        new_context = new_context.register_overload(&local_name, member_type.clone());
                    }
                    // Record types imported from a module must also be registered as
                    // aliases so that ConstructorCall (TypeName:{...}) can find them.
                    if !matches!(member_type, Type::Function(..)) {
                        let (alias_var, alias_type) =
                            resolve_imported_alias(context, module_path, &local_name, &local_name, &member_type);
                        new_context = new_context.clone().push_var_type(alias_var, alias_type, &new_context);
                    }
                }
            }
        }
        UseSelector::Items(items) => {
            use crate::components::language::use_lang::UseItem;
            for item in items {
                let local_name = item.alias.as_ref().unwrap_or(&item.name).clone();

                let member_type = match mod_type.get_type_from_name(&item.name) {
                    Ok(member_type) => member_type,
                    Err(_) => {
                        if mod_type.has_private_member(&item.name) {
                            errors.push(TypRError::Type(TypeError::PrivateImport(
                                item.name.clone(),
                                module_path.join("::"),
                                help_data.clone(),
                            )));
                        } else {
                            errors.push(TypRError::Type(TypeError::UndefinedVariable(Lang::Variable {
                                name: item.name.clone(),
                                is_opaque: false,
                                related_type: builder::any_type(),
                                help_data: help_data.clone(),
                            })));
                        }
                        continue;
                    }
                };

                // Conflict with another import in this directive
                if imported_names.contains(&local_name) {
                    errors.push(TypRError::Type(TypeError::ImmutableVariable(
                        Var::from_name(&local_name),
                        Var::from_name(&local_name),
                    )));
                    continue;
                }

                // Conflict with existing local (see Wildcard branch above for why
                // stdlib placeholders / overloadable functions are excluded from
                // this check).
                if has_real_conflict(context, &local_name, &member_type) {
                    errors.push(TypRError::Type(TypeError::ImmutableVariable(
                        Var::from_name(&local_name),
                        Var::from_name(&local_name),
                    )));
                    continue;
                }

                imported_names.insert(local_name.clone());
                new_context =
                    new_context
                        .clone()
                        .push_var_type(Var::from_name(&local_name), member_type.clone(), &new_context);
                if member_type.is_function() {
                    new_context = new_context.register_overload(&local_name, member_type.clone());
                }
                // Record types imported from a module must also be registered
                // as aliases so that ConstructorCall (TypeName:{...}) can find them.
                if !matches!(member_type, Type::Function(..)) {
                    let (alias_var, alias_type) =
                        resolve_imported_alias(context, module_path, &item.name, &local_name, &member_type);
                    new_context = new_context.clone().push_var_type(alias_var, alias_type, &new_context);
                }
            }
        }
    }

    TypeContext::new(builder::empty_type(), expr.clone(), new_context).with_errors(errors)
}

#[inline(never)]
fn typing_array_constructor_call(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::ArrayConstructorCall {
        type_name,
        elements,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_array_constructor_call: called on a non-matching expression")
    };
    let resolved_alias = context.get_type_from_aliases(&Var::from_name(type_name));
    match resolved_alias.as_ref().map(|t| t.reduce(context)) {
        // Vector alias (`type V <- Vec[#N, T]`): every element must be a
        // subtype of `T`. Unlike the multi-dimensional `Array[N, T]` case
        // below, this carries no shape, so it is checked element-wise here
        // rather than deferred to the transpiler; a literal size mismatch
        // is left to the generated runtime `validate_{name}` (length check).
        Some(Type::Vec(VecType::Vector, _size, elem_type, _)) => {
            let mut errors: Vec<TypRError> = Vec::new();
            for el in elements {
                let el_tc = typing(context, el);
                errors.extend(el_tc.errors);
                if !el_tc.value.is_subtype(&elem_type, context).0 {
                    errors.push(TypRError::Type(TypeError::Param((*elem_type).clone(), el_tc.value)));
                }
            }
            TypeContext::new(
                Type::Alias(type_name.clone(), vec![], false, h.clone()),
                expr.clone(),
                context.clone(),
            )
            .with_errors(errors)
        }
        Some(_) => TypeContext::new(
            Type::Alias(type_name.clone(), vec![], false, h.clone()),
            expr.clone(),
            context.clone(),
        ),
        None => TypeContext::new(builder::any_type(), expr.clone(), context.clone()),
    }
}

#[inline(never)]
fn typing_union_constructor(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::UnionConstructor {
        union_name,
        variant_name,
        fields,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_union_constructor: called on a non-matching expression")
    };
    let union_target = context
        .get_matching_alias_signature(&Var::from_name(union_name))
        .map(|(target, _)| target);
    let Some(union_target) = union_target else {
        return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![
            TypRError::Type(TypeError::AliasNotFound(Type::Alias(
                union_name.clone(),
                vec![],
                false,
                h.clone(),
            ))),
        ]);
    };
    let members = flatten_operator_union(&union_target);
    let tag_member = members.iter().find_map(|m| match m {
        Type::Tag(name, inner, _) if name == variant_name => Some((**inner).clone()),
        _ => None,
    });
    let alias_member = members
        .iter()
        .any(|m| matches!(m, Type::Alias(name, ..) if name == variant_name));
    if let Some(inner) = tag_member {
        // Tag member (declared as `.Variant(...)` in the union): the
        // generated R constructor is always `Variant <- function(x)
        // { ... }` — one positional payload, never named fields —
        // whether that payload is scalar or itself record-shaped.
        // Only a genuinely empty payload with no fields at all is a
        // legitimate use of this qualified syntax (a bare reference
        // to a zero-arg tag, e.g. `Color.Red`); everything else must
        // go through `.Variant(value)` instead.
        if matches!(inner, Type::Empty(_)) && fields.is_empty() {
            TypeContext::new(
                Type::Alias(union_name.clone(), vec![], false, h.clone()),
                expr.clone(),
                context.clone(),
            )
        } else {
            TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![TypRError::Type(
                TypeError::TagFieldConstructorNotSupported(variant_name.clone(), union_name.clone(), h.clone()),
            )])
        }
    } else if alias_member {
        // Record-alias union member (e.g. `type Color <- .Red | Rgb;`
        // with `type Rgb <- list{...}`): `Rgb` is itself a real
        // top-level alias with a proper named-field constructor, so
        // delegate to the exact same validation `Rgb:{...}` would get
        // as a standalone constructor call.
        constructor_call(context, expr, &[], variant_name, fields, &None, &[], h)
    } else {
        TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![TypRError::Type(
            TypeError::UnknownUnionVariant(variant_name.clone(), union_name.clone(), h.clone()),
        )])
    }
}

#[inline(never)]
fn typing_validating_cast(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::ValidatingCast {
        expression,
        type_name,
        literal_type,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_validating_cast: called on a non-matching expression")
    };
    let expr_tc = typing(context, expression);
    match literal_type {
        // `expr as! [Any, int]` / `Vec[N, T]` / `Array[N, T]`: no
        // declared alias exists, so the type is registered on the
        // fly (like an anonymous array/record type appearing in a
        // signature) so a `validate_<name>`/`as.<name>` cast gets
        // emitted for the transpiler to call.
        Some(t) => TypeContext::new(
            t.clone(),
            expr.clone(),
            context.clone().push_types(std::slice::from_ref(t)),
        )
        .with_errors(expr_tc.errors),
        None => {
            let alias_type = Type::Alias(type_name.clone(), vec![], false, h.clone());
            TypeContext::new(alias_type, expr.clone(), context.clone()).with_errors(expr_tc.errors)
        }
    }
}

#[inline(never)]
fn typing_while_loop(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::WhileLoop {
        condition,
        body,
        help_data: h,
    } = expr
    else {
        unreachable!("typing_while_loop: called on a non-matching expression")
    };
    let cond_tc = typing(context, condition);
    let mut errors = cond_tc.errors;
    if !reduce_type(context, &cond_tc.value).is_boolean() {
        errors.push(TypRError::Type(TypeError::WrongExpression(condition.get_help_data())));
    }
    let body_tc = typing(&context.clone().set_in_loop(true), body);
    errors.extend(body_tc.errors);
    TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone()).with_errors(errors)
}

/// Literals and the other leaves whose type comes straight from the node, with
/// no sub-expression to type. Grouped in one function so that `typing_impl`
/// keeps none of their temporaries in its own frame.
#[inline(never)]
fn typing_leaf(context: &Context, expr: &Lang) -> TypeContext {
    match expr {
        Lang::Number { value: n, help_data: h } => (
            Type::Number(crate::components::r#type::tnumber::Tnum::Val(*n), h.clone()),
            expr.clone(),
            context.clone(),
        )
            .into(),
        Lang::Integer { value: i, help_data: h } => (
            builder::integer_type(*i).set_help_data(h.clone()),
            expr.clone(),
            context.clone(),
        )
            .into(),
        Lang::Bool { value: b, help_data: h } => (
            Type::Boolean(crate::components::r#type::tbool::Tbool::Val(*b), h.clone()),
            expr.clone(),
            context.clone(),
        )
            .into(),
        Lang::Char { value: s, help_data: h } => (
            builder::character_type(s).set_help_data(h.clone()),
            expr.clone(),
            context.clone(),
        )
            .into(),
        Lang::Null(h) => (Type::Null(h.clone()), expr.clone(), context.clone()).into(),
        Lang::Empty(h) => (Type::Empty(h.clone()), expr.clone(), context.clone()).into(),
        Lang::NA(h) => (Type::NA(h.clone()), expr.clone(), context.clone()).into(),
        Lang::Dots(h) => Type::Any(h.clone()).with_lang(expr, context).into(),
        Lang::VecBlock { help_data: h, .. } | Lang::RBlock { help_data: h, .. } => {
            TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone())
        }
        Lang::Comment { help_data: h, .. }
        | Lang::ModuleImport { help_data: h, .. }
        | Lang::Import { help_data: h, .. }
        | Lang::Test { help_data: h, .. }
        | Lang::Use { help_data: h, .. } => TypeContext::new(Type::Empty(h.clone()), expr.clone(), context.clone()),
        Lang::GenFunc { .. } => TypeContext::new(builder::unknown_function_type(), expr.clone(), context.clone()),
        Lang::VecFunctionApp { .. } | Lang::Exp { .. } | Lang::TypePattern { .. } | Lang::Union(_, _, _) => {
            builder::any_type().with_lang(expr, context).into()
        }
        _ => unreachable!("typing_leaf: called on a non-leaf expression"),
    }
}

#[inline(never)]
fn typing_scope(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::Scope { body, help_data: h } = expr else {
        unreachable!("typing_scope: called on a non-matching expression")
    };
    if body.len() == 1 {
        typing(context, &body[0])
    } else {
        typing(
            context,
            &Lang::Lines {
                value: body.to_vec(),
                help_data: h.clone(),
            },
        )
    }
}

/// `eval()` for a declaration whose `lang` must come back unchanged.
#[inline(never)]
fn eval_keeping_lang(context: &Context, expr: &Lang) -> TypeContext {
    eval(context, expr).with_lang(expr)
}

/// True if `name` is already bound in `context` to something that genuinely
/// clashes with the member being imported. Two cases are *not* a real
/// conflict:
/// - the generic stdlib placeholder (`Any`-typed variable paired with
///   `UnknownFunction`) that every untyped R/JS builtin name (`Position`,
///   `Reduce`, `t`, ...) gets preloaded as;
/// - an existing function overload of the same name whose first parameter
///   type differs from the imported function's first parameter type. TypR
///   dispatches same-named functions structurally on their first parameter
///   (see `Context::get_functions_from_type`), so importing `length` for a new
///   first-parameter type (e.g. a user `Scene`) alongside the stdlib
///   overloads of `length` is a legitimate overload, not a redefinition.
///
/// G6 (audit_type_checking.md): a non-function member imported via `use
/// module::Name;` is re-registered locally as an alias so `ConstructorCall`
/// (`TypeName:{...}`) can find it. The module's *exported* `Type::Module`
/// only carries each member's already-reduced target type (built in the
/// `Lang::Module` eval arm) — it has no slot for "this alias takes N type
/// parameters", so naively calling `Context::push_alias(name, type)` here
/// always registers the import with **zero** generics (it builds a fresh
/// `Var` typed `Type::Params(vec![])`), regardless of how many the alias
/// actually declares. For a generic alias (`type Box<T> <- list{value:T};`)
/// this made `use M::Box; let b: Box<int> <- ...;` fail with a bogus
/// "Box expects 0 type argument, found 1" from the G3 arity check.
///
/// Fix: the declaring module's *own* typing context — with the alias
/// correctly registered as `(Var("Box", Type::Params([T])), target_type)`,
/// exactly like a top-level `Lang::Alias` — is already kept around via
/// `Context::store_module_inner_context` (originally for transpilation /
/// incremental-cache replay, see `CLAUDE.md`). Re-resolve the alias's
/// signature through that inner context instead of trusting the exported
/// member type's shape. Falls back to the old zero-generics registration
/// when no inner context is available (e.g. cache-cold cross-file resolution
/// paths) — no worse than before, and non-generic aliases are unaffected
/// either way.
fn resolve_imported_alias(
    context: &Context,
    module_path: &[String],
    original_name: &str,
    local_name: &str,
    fallback_type: &Type,
) -> (Var, Type) {
    let inner_signature = module_path
        .last()
        .and_then(|seg| context.get_module_inner_context(seg))
        .and_then(|inner| inner.get_matching_alias_signature(&Var::from_name(original_name)));
    match inner_signature {
        Some((target_type, generics)) => (
            Var::from_name(local_name).set_type(Type::Params(generics, HelpData::default())),
            target_type,
        ),
        None => (
            Var::from_name(local_name).set_type(builder::params_type()),
            fallback_type.clone(),
        ),
    }
}

/// Used by `use module::Name;` to avoid rejecting a legitimate import.
fn has_real_conflict(context: &Context, name: &str, member_type: &Type) -> bool {
    let new_first_param = member_type.get_first_parameter();
    context.variables().any(|(v, t)| {
        v.get_name() == name
            && !(v.get_type().is_any() && t.is_unknown_function())
            && !(t.is_function()
                && member_type.is_function()
                && match (t.get_first_parameter(), &new_first_param) {
                    (Some(existing), Some(new)) => existing != *new,
                    _ => false,
                })
    })
}

/// Flatten a nested `Type::Operator(Union, ...)` tree into a flat `HashSet<Type>`.
pub fn flatten_operator_union(typ: &Type) -> HashSet<Type> {
    match typ {
        Type::Operator(TypeOperator::Union, t1, t2, _) => {
            let mut set = flatten_operator_union(t1);
            set.extend(flatten_operator_union(t2));
            set
        }
        other => {
            let mut set = HashSet::new();
            set.insert(other.clone());
            set
        }
    }
}

/// `Self:{ field = expr, ...base }` (generic_constructor.md §3-§4): builds a
/// value of the same concrete type as the enclosing function's first
/// parameter (`context.self_type`), validating `fields` against that type's
/// shape when known, and always returning `Self` itself as the result type
/// (never a recomputed merge) so the concrete type survives untouched.
fn typing_self_constructor(
    context: &Context,
    expr: &Lang,
    fields: &[ArgumentValue],
    spreads: &[Lang],
    h: &HelpData,
) -> TypeContext {
    let mut errors: Vec<TypRError> = Vec::new();

    let Some(self_type) = context.self_type.clone() else {
        errors.push(TypRError::Type(TypeError::SelfOutsideContext(h.clone())));
        return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(errors);
    };
    let Some(base_expr) = spreads.first() else {
        errors.push(TypRError::Type(TypeError::SelfOutsideContext(h.clone())));
        return TypeContext::new(self_type, expr.clone(), context.clone()).with_errors(errors);
    };

    // RFC §4.2 condition 2: `base` must be typed as `Self`, or a
    // structurally compatible subtype of it.
    let base_tc = typing(context, base_expr);
    errors.extend(base_tc.errors);
    if !base_tc.value.is_subtype(&self_type, context).0 {
        errors.push(TypRError::Type(TypeError::SpreadTypeMismatch(
            self_type.clone(),
            base_tc.value.clone(),
            base_expr.get_help_data(),
        )));
    }

    let mut seen = std::collections::HashSet::new();
    for f in fields {
        if !seen.insert(f.get_argument()) {
            errors.push(TypRError::Type(TypeError::DuplicateField(f.get_argument(), h.clone())));
        }
    }

    match self_type.reduce(context) {
        Type::Record(record_fields, _) => {
            for f in fields {
                let fname = f.get_argument();
                match record_fields.iter().find(|rf| rf.get_argument_str() == fname) {
                    Some(rf) => {
                        let value_tc = typing(context, &f.get_value());
                        errors.extend(value_tc.errors);
                        if !value_tc.value.is_subtype(&rf.get_type(), context).0 {
                            errors.push(TypRError::Type(TypeError::Param(rf.get_type(), value_tc.value)));
                        }
                    }
                    None => {
                        errors.push(TypRError::Type(TypeError::FieldNotFound(
                            (fname, h.clone()),
                            self_type.clone(),
                        )));
                    }
                }
            }
        }
        // Record-kinded generic, interface, or anything else without a
        // statically known field set: skip shape validation but still type
        // each field value so internal errors surface (RFC §7.1/§7.2).
        _ => {
            for f in fields {
                errors.extend(typing(context, &f.get_value()).errors);
            }
        }
    }

    TypeContext::new(self_type, expr.clone(), context.clone()).with_errors(errors)
}

/// Shallow merge of record field types by name, override winning on
/// conflict and order-of-appearance otherwise preserved (spread_operator2.md).
pub fn merge_record_fields_override(base: &[ArgumentType], overrides: &[ArgumentType]) -> Vec<ArgumentType> {
    let mut result = base.to_vec();
    for over in overrides {
        let name = over.get_argument_str();
        match result.iter().position(|f| f.get_argument_str() == name) {
            Some(pos) => result[pos] = over.clone(),
            None => result.push(over.clone()),
        }
    }
    result
}

/// Length of a literal range `a:b` / `a:s:b` (parsed as `seq(a, b, step)`), `None` for anything else.
fn literal_range_len(member: &Lang) -> Option<i32> {
    let Lang::FunctionApp {
        identifier, arguments, ..
    } = member
    else {
        return None;
    };
    match (&**identifier, arguments.as_slice()) {
        (
            Lang::Variable { name, .. },
            [Lang::Integer { value: a, .. }, Lang::Integer { value: b, .. }, Lang::Integer { value: step, .. }],
        ) if name == "seq" && *step != 0 && (b - a) / step >= 0 => Some((b - a) / step + 1),
        _ => None,
    }
}

/// Result type of comparing `t1` with `t2` when at least one side is a
/// one-dimensional vector and the element types are comparable: a vector of
/// booleans whose length is that of the vector side(s). `None` otherwise.
fn vectorized_comparison(context: &Context, t1: &Type, t2: &Type) -> Option<Type> {
    let split = |t: &Type| match t {
        Type::Vec(vt, _, e, h) if !matches!(**e, Type::Vec(..)) => {
            Some((vt.clone(), t.vec_length()?, (**e).clone(), h.clone()))
        }
        _ => None,
    };
    let (s1, s2) = (split(t1), split(t2));
    let (e1, e2) = (
        s1.as_ref().map_or_else(|| t1.clone(), |s| reduce_type(context, &s.2)),
        s2.as_ref().map_or_else(|| t2.clone(), |s| reduce_type(context, &s.2)),
    );
    let (e1, e2) = (e1.generalize(), e2.generalize());
    let numeric = |t: &Type| matches!(t, Type::Integer(..) | Type::Number(..));
    if s1.is_none() && s2.is_none()
        || !(e1 == e2 || numeric(&e1) && numeric(&e2) || e1.is_subtype(&e2, context).0 || e2.is_subtype(&e1, context).0)
    {
        return None;
    }
    let (vt, n, _, h) = match (s1, s2) {
        (Some((vt, n1, _, h)), Some((_, n2, _, _))) => (vt, if n1 == n2 { n1 } else { builder::any_type() }, (), h),
        (Some((vt, n, _, h)), None) | (None, Some((vt, n, _, h))) => (vt, n, (), h),
        (None, None) => return None,
    };
    Some(Type::vec(vt, n, builder::boolean_type(), h))
}

#[cfg(test)]
mod tests {
    use crate::utils::fluent_parser::FluentParser;
    //use crate::processes::parsing::parse;
    use super::*;

    fn check_source(src: &str) -> TypingResult {
        let ast = crate::processes::parsing::parse_from_string(src, "test");
        typing_with_errors(&Context::default(), &ast)
    }

    const POINTS: &str = "type Pt <- list { x: int };\nlet a <- Pt:{ x = 1 };\nlet b <- Pt:{ x = 2 };\n";

    #[test]
    fn comparison_without_definition_is_refused() {
        // cases/0240: R has no comparison for these values.
        for op in ["==", "<", ">", "<=", ">="] {
            let result = check_source(&format!("{POINTS}let r <- a {op} b;"));
            let errors = format!("{:?}", result.get_errors());
            assert!(errors.contains("OperatorNotDefined"), "{op}: {errors}");
        }
        for src in [
            "let r <- .Some(3); let c <- r == r;".to_string(),
            "let f <- fn(x: int): int { x }; let c <- f == f;".to_string(),
            format!("{POINTS}let c <- [a, b] == [a, b];"),
        ] {
            assert!(check_source(&src).has_errors(), "accepted: {src}");
        }
    }

    #[test]
    fn comparison_uses_the_definition_and_its_types() {
        let mixed = "let `==` <- fn(p: Pt, k: int): bool { p$x == k };\n";
        assert!(!check_source(&format!("{POINTS}{mixed}let r: bool <- a == 1;")).has_errors());
        // The definition above says nothing about two points.
        assert!(check_source(&format!("{POINTS}{mixed}let r <- a == b;")).has_errors());
    }

    #[test]
    fn plain_comparisons_need_no_definition() {
        for src in [
            "let r: bool <- 1 < 2.5;",
            "let f <- fn(a: char, b: char): bool { a == b };",
            "let f <- fn(x: int | null): bool { x == null };",
            "type Pt <- list { x: int }; let f <- fn(x: Pt | null): bool { x == null };",
            "type Lt <- interface { `<`: (Self, Self) -> bool }; let f <- fn(a: Lt@A, b: Lt@A): bool { a < b };",
            "let c <- \"a\" == \"b\" || true == false;",
        ] {
            let result = check_source(src);
            assert!(!result.has_errors(), "{src}: {:?}", result.get_errors());
        }
    }

    #[test]
    fn generic_comparison_needs_the_operator_in_its_bound() {
        // cases/0246: an unbounded generic may be a record.
        for src in [
            "let f <- fn(a: T, b: T): bool { a < b };",
            "type Lt <- interface { `<`: (Self, Self) -> bool }; let f <- fn(a: Lt@A, b: Lt@A): bool { a > b };",
        ] {
            let errors = format!("{:?}", check_source(src).get_errors());
            assert!(errors.contains("OperatorNotDefined"), "{src}: {errors}");
        }
    }

    #[test]
    fn primitives_satisfy_comparison_operator_interfaces() {
        // cases/0239: scalar primitives satisfy interfaces requiring comparison operators.
        let src = "\
            type Lt <- interface { `<`: (Self, Self) -> bool };\n\
            type Same <- interface { `==`: (Self, Self) -> bool };\n\
            let largest <- fn(a: Lt@A, b: Lt@A): Lt@A { if (a < b) { b } else { a } };\n\
            let same <- fn(a: Same@A, b: Same@A): bool { a == b };\n\
            let ok: bool <- largest(2, 3) == 3 && largest(1.5, 2.5) == 2.5 && same(\"a\", \"a\") && same(true, true);\n";
        let result = check_source(src);
        assert!(!result.has_errors(), "{:?}", result.get_errors());

        for op in ["==", "!=", "<", "<=", ">", ">="] {
            let op_src = format!(
                "type Cmp <- interface {{ `{op}`: (Self, Self) -> bool }};\n\
                 let cmp <- fn(a: Cmp@A, b: Cmp@A): bool {{ a {op} b }};\n\
                 let r: bool <- cmp(1, 2);\n"
            );
            let res = check_source(&op_src);
            assert!(!res.has_errors(), "{op}: {:?}", res.get_errors());
        }

        // Non-comparable types, mismatched bound arguments, and wrong return types stay rejected.
        for bad in [
            "type Lt <- interface { `<`: (Self, Self) -> bool };\n\
             type Pt <- list { x: int };\n\
             let largest <- fn(a: Lt@A, b: Lt@A): Lt@A { if (a < b) { b } else { a } };\n\
             let r <- largest(Pt:{ x = 1 }, Pt:{ x = 2 });",
            "type Lt <- interface { `<`: (Self, Self) -> bool };\n\
             let largest <- fn(a: Lt@A, b: Lt@A): Lt@A { if (a < b) { b } else { a } };\n\
             let r <- largest(2, \"a\");",
            "type Same <- interface { `==`: (Self, Self) -> bool };\n\
             let same <- fn(a: Same@A, b: Same@A): bool { a == b };\n\
             let r <- same(null, null);",
            "type Bad <- interface { `<`: (Self, Self) -> int };\n\
             let f <- fn(a: Bad@A, b: Bad@A): int { a < b };\n\
             let r <- f(1, 2);",
        ] {
            assert!(check_source(bad).has_errors(), "accepted: {bad}");
        }
    }

    #[test]
    fn test_function_application_unknown_function() {
        // Test that calling an unknown function collects an error instead of panicking
        let res = "typr(true)".parse::<Lang>().unwrap();
        let context = Context::default();
        let result = typing_with_errors(&context, &res);

        // Should have collected an error for the unknown function
        assert!(result.has_errors(), "Expected an error for unknown function 'typr'");

        // The inferred type should be Any when the function is not found
        assert_eq!(result.get_type().clone(), builder::any_type());
    }

    // --- c(...) polymorphic resolution (see c_constructor spec) ---

    #[test]
    fn test_c_homogeneous_scalars() {
        // Rule 3: c(1, 2, 3) : Vec[3, int]
        let typ = FluentParser::new().check_typing("c(1, 2, 3)");
        assert_eq!(typ.pretty(), "Vec[3, int]");
    }

    #[test]
    fn test_c_concatenates_same_type_scalar_variables() {
        let result = check_source("let f <- fn(x: int, y: int): [int] { c(x, y) };");
        assert!(!result.has_errors(), "{:?}", result.errors);
    }

    #[test]
    fn test_c_concatenates_same_type_vector_variables() {
        let result = check_source("let f <- fn(x: [int], y: [int]): [int] { c(x, y) };");
        assert!(!result.has_errors(), "{:?}", result.errors);
    }

    #[test]
    fn test_c_any_argument_produces_any_vector() {
        let result = check_source("let g <- fn(x: Any): [Any] { c(x, \"b\") };");
        assert!(!result.has_errors(), "{:?}", result.errors);
    }

    #[test]
    fn test_c_rejects_mixed_scalar_types() {
        let result = check_source("c(1, \"b\")");
        assert!(result.has_errors(), "Expected an error for mixed scalar types");
    }

    #[test]
    fn test_c_concat_vectors() {
        // Rule 1: c(c(1, 2), c(3, 4, 5)) : Vec[5, int]
        let typ = FluentParser::new().check_typing("c(c(1, 2), c(3, 4, 5))");
        assert_eq!(typ.pretty(), "Vec[5, int]");
    }

    #[test]
    fn test_c_concat_records() {
        // Rule 2: c(:{a = 1}, :{b = "x"}) : list{a: int, b: ...}
        let typ = FluentParser::new().check_typing("c(:{a = 1}, :{b = 2})");
        match typ {
            Type::Record(fields, _) => {
                let names: std::collections::HashSet<String> =
                    fields.iter().map(|f| f.get_argument_str().to_string()).collect();
                assert!(names.contains("a") && names.contains("b"));
            }
            other => panic!("Expected a record, got {}", other.pretty()),
        }
    }

    #[test]
    fn test_c_empty() {
        // c() : Vec[0, Any]
        let typ = FluentParser::new().check_typing("c()");
        assert_eq!(typ.pretty(), "Vec[0, any]");
    }

    #[test]
    fn test_c_scalar_with_vector_is_error() {
        // Rule 4: c(1, c(2, 3)) is a type error (no rule applies)
        let fp = FluentParser::new().push("c(1, c(2, 3))").parse_type_next();
        assert!(!fp.get_last_log().is_empty(), "Expected a type error for c(1, c(2, 3))");
    }

    #[test]
    fn test_c_record_with_scalar_is_error() {
        // Rule 4: c(:{a = 1}, 3) is a type error
        let fp = FluentParser::new().push("c(:{a = 1}, 3)").parse_type_next();
        assert!(
            !fp.get_last_log().is_empty(),
            "Expected a type error for a record concatenated with a scalar"
        );
    }

    #[test]
    fn test_let1() {
        let context = Context::default();
        let lang = Var::default().set_name("a");
        let typ = builder::integer_type_default();
        let context2 = context.clone().push_var_type(lang.clone(), typ.clone(), &context);
        assert_eq!(context2.get_type_from_variable(&lang), Ok(typ));
    }

    #[test]
    fn test_let3() {
        let fp = FluentParser::new()
            .push("let n <- 8;")
            .parse_type_next()
            .push("n")
            .parse_next();
        assert_eq!(fp.get_last_type(), builder::integer_type(8));
    }

    #[test]
    fn test_simple_signature1() {
        let val = FluentParser::new()
            .push("@as__character: (Any) -> char;")
            .parse_type_next()
            .push("as__character(3)")
            .parse_type_next()
            .get_last_type();
        assert_eq!(val, builder::character_type_default());
    }

    #[test]
    fn test_function_return_type1() {
        let typ = FluentParser::new()
            .set_context(Context::default())
            .push("@incr: (int) -> int;")
            .parse_type_next()
            .push("incr([1, 2])")
            .parse_type_next()
            .get_last_type();
        assert_eq!(typ, builder::array_type2(2, builder::integer_type_default()));
    }

    #[test]
    fn test_function_return_type2() {
        // `scale` collides with the untyped base-R builtin name preloaded as
        // `UnknownFunction` (see `functions_R.txt`). The locally declared
        // `@scale: (bool, int) -> bool;` signature wins, giving
        // `scale([true, false], 2)` the array-broadcast type `[2, bool]`
        // (same pattern as `test_vectorization_binary_function` with a
        // non-colliding name). Previously the 0-arg `UnknownFunction`
        // placeholder leaked through via a vectorization match that ignored
        // arity (`FunctionType::infer_return_type_vectorized` zipped a
        // 2-argument call against its empty parameter list); that path now
        // requires matching arity, so the real signature is the only match.
        let typ = FluentParser::new()
            .set_context(Context::default())
            .push("@scale: (bool, int) -> bool;")
            .parse_type_next()
            .push("scale([true, false], 2)")
            .parse_type_next()
            .get_last_type();
        assert_eq!(typ, builder::array_type2(2, builder::boolean_type()));
    }

    // DataFrame tests

    #[test]
    fn test_dataframe_parsing_simple() {
        let res = "data_frame(x = [1, 2, 3]) ".parse::<Lang>().unwrap();
        println!("{:?}", res);
        assert_eq!(res.simple_print(), "DataFrame");
    }

    #[test]
    fn test_dataframe_type_simple() {
        let expr = "data_frame(x = [1, 2, 3]) ".parse::<Lang>().unwrap();
        let result = typing_with_errors(&Context::default(), &expr);
        let typ = result.get_type().clone();
        println!("typ: {:?}", typ);
        assert!(
            matches!(typ, Type::Vec(VecType::DataFrame, _, _, _)),
            "Expected Vec(DataFrame, ...) but got {:?}",
            typ
        );
    }

    #[test]
    fn test_generic_inside_returned_record_is_substituted() {
        // `T`/`U` sit inside the record body of the return type: the
        // named-generic match used to substitute `#N` and leave them bare.
        let typ = FluentParser::new()
            .set_context(Context::default())
            .push("@df2: (a: [#N, T], b: [#N, U]) -> df[#N]{a: T, b: U};")
            .parse_type_next()
            .push("df2([1, 2], [\"x\", \"y\"])")
            .parse_type_next()
            .get_last_type();
        assert!(matches!(typ, Type::Vec(VecType::DataFrame, _, _, _)), "{typ:?}");
        assert!(!typ.has_generic(), "generics left in {}", typ.pretty());
    }

    #[test]
    fn test_dataframe_dollar_access() {
        let fp = FluentParser::new()
            .push("let df <- data_frame(x = [1, 2, 3]);")
            .parse_type_next();
        let context = fp.context.clone();
        let df_type = context.get_type_from_existing_variable(Var::from_name("df"));
        println!("df type: {:?}", df_type);
        use crate::processes::parsing::parse_from_string;
        let expr = parse_from_string("df$x", "test");
        let tc = typing(&context, &expr);
        println!("df$x type: {:?}", tc.value);
        assert!(
            matches!(tc.value, Type::Vec(VecType::Vector, _, _, _)),
            "Expected Vec(Vector, ...) but got {:?}",
            tc.value
        );
    }

    #[test]
    fn test_dataframe_dollar_unknown_field() {
        let fp = FluentParser::new()
            .push("let df <- data_frame(x = [1, 2, 3]);")
            .parse_type_next();
        let context = fp.context.clone();
        use crate::processes::parsing::parse_from_string;
        let expr = parse_from_string("df$unknown", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(result.has_errors(), "Expected a FieldNotFound error for df$unknown");
    }

    #[test]
    fn test_dataframe_dollar_preserves_inner_type() {
        let fp = FluentParser::new()
            .push("let df <- data_frame(x = [\"a\", \"b\", \"c\"]);")
            .parse_type_next();
        let context = fp.context.clone();
        use crate::processes::parsing::parse_from_string;
        let expr = parse_from_string("df$x", "test");
        let tc = typing(&context, &expr);
        let typ = tc.value.clone();
        if let Type::Vec(VecType::Vector, _, inner, _) = &typ {
            println!("inner type: {:?}", inner);
            assert!(
                matches!(&**inner, Type::Any(_) | Type::Char(_, _)),
                "Expected inner type to be Any or Char but got {:?}",
                inner
            );
        } else {
            panic!("Expected Vec(Vector, ...) but got {:?}", typ);
        }
    }

    #[test]
    fn test_dataframe_dollar_numeric_columns() {
        let fp = FluentParser::new()
            .push("let df <- data_frame(x = [1.0], y = [2.0]);")
            .parse_type_next();
        let context = fp.context.clone();
        use crate::processes::parsing::parse_from_string;
        let expr = parse_from_string("df$x", "test");
        let tc = typing(&context, &expr);
        let typ = tc.value.clone();
        assert!(
            matches!(typ, Type::Vec(VecType::Vector, _, _, _)),
            "Expected Vec(Vector, ...) but got {:?}",
            typ
        );
        if let Type::Vec(VecType::Vector, _, inner, _) = &typ {
            assert!(
                matches!(**inner, Type::Number(_, _)),
                "Expected inner type to be Number but got {:?}",
                inner
            );
        }
    }

    #[test]
    fn test_dataframe_not_subtype_of_record() {
        use crate::components::r#type::argument_type::ArgumentType;
        use crate::components::r#type::vector_type::VecType;
        use std::collections::HashSet;

        let mut fields = HashSet::new();
        fields.insert(ArgumentType::new("Training", &builder::character_type_default()));
        fields.insert(ArgumentType::new("Pulse", &builder::integer_type_default()));

        let record_type = Type::Record(fields, HelpData::default());
        let df_type = Type::vec(
            VecType::DataFrame,
            builder::integer_type(3),
            record_type.clone(),
            HelpData::default(),
        );

        let context = Context::default();
        assert!(
            !df_type.is_subtype(&record_type, &context).0,
            "DataFrame should not be a subtype of Record"
        );
    }

    #[test]
    fn test_record_not_subtype_of_dataframe() {
        use crate::components::r#type::argument_type::ArgumentType;
        use crate::components::r#type::vector_type::VecType;
        use std::collections::HashSet;

        let mut fields = HashSet::new();
        fields.insert(ArgumentType::new("Training", &builder::character_type_default()));
        fields.insert(ArgumentType::new("Pulse", &builder::integer_type_default()));

        let record_type = Type::Record(fields, HelpData::default());
        let df_type = Type::vec(
            VecType::DataFrame,
            builder::integer_type(3),
            record_type.clone(),
            HelpData::default(),
        );

        let context = Context::default();
        assert!(
            !record_type.is_subtype(&df_type, &context).0,
            "Record should not be a subtype of DataFrame"
        );
    }

    #[test]
    fn test_alias_missing_generics_error() {
        use crate::processes::parsing::parse2;
        let res = parse2("type Okay <- int;".into()).unwrap();
        let context = Context::default();
        let result = typing_with_errors(&context, &res);

        assert!(
            !result.has_errors(),
            "Simple type alias without generics should not have errors"
        );
    }

    #[test]
    fn test_module_type_access_pub_valid() {
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module geo { @pub type Meters <- int; };")
            .parse_type_next();
        let context = fp.context.clone();

        let expr = parse_from_string("let x: geo::Meters <- 50;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            !result.has_errors(),
            "Expected no errors for @pub type access geo::Meters, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_module_type_access_pub_type_mismatch() {
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module geo { @pub type Meters <- int; };")
            .parse_type_next();
        let context = fp.context.clone();

        let expr = parse_from_string("let x: geo::Meters <- true;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.has_errors(),
            "Expected a type mismatch error when assigning Boolean to geo::Meters (int)"
        );
    }

    #[test]
    fn test_module_type_access_private_not_accessible() {
        use crate::components::error_message::type_error::TypeError;
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module geo { type Meters <- int; };")
            .parse_type_next();
        let context = fp.context.clone();

        let expr = parse_from_string("let x: geo::Meters <- true;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.has_errors(),
            "Expected AliasNotFound for private type geo::Meters"
        );
        assert!(
            result
                .get_errors()
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::AliasNotFound(_)))),
            "Expected AliasNotFound error but got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_use_private_member_emits_private_import_error() {
        use crate::components::error_message::type_error::TypeError;
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module mymod { let secret <- 42; @pub let visible <- 1; };")
            .parse_type_next();
        let context = fp.context.clone();
        let expr = parse_from_string("use mymod::secret;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(result.has_errors(), "Expected PrivateImport error for private member");
        assert!(
            result.get_errors().iter().any(|e| matches!(
                e,
                TypRError::Type(TypeError::PrivateImport(name, module, _))
                    if name == "secret" && module == "mymod"
            )),
            "Expected PrivateImport error but got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_use_undefined_member_still_emits_undefined_variable() {
        use crate::components::error_message::type_error::TypeError;
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module mymod { @pub let visible <- 1; };")
            .parse_type_next();
        let context = fp.context.clone();
        let expr = parse_from_string("use mymod::nonexistent;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.has_errors(),
            "Expected UndefinedVariable error for missing member"
        );
        assert!(
            result
                .get_errors()
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::UndefinedVariable(_)))),
            "Expected UndefinedVariable error but got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_unimported_public_variable_reference_produces_variable_not_imported_error() {
        use crate::components::error_message::type_error::TypeError;
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module geo { @pub let circle_ratio <- 3.14; };")
            .parse_type_next();
        let context = fp.context.clone();
        let expr = parse_from_string("let y <- circle_ratio;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.get_errors().iter().any(|e| matches!(
                e,
                TypRError::Type(TypeError::VariableNotImported(name, module, is_public, _))
                    if name == "circle_ratio" && module == "geo" && *is_public
            )),
            "Expected VariableNotImported error but got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_unimported_private_variable_reference_reports_it_as_private() {
        use crate::components::error_message::type_error::TypeError;
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module geo { let secret_value <- 42; };")
            .parse_type_next();
        let context = fp.context.clone();
        let expr = parse_from_string("let y <- secret_value;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.get_errors().iter().any(|e| matches!(
                e,
                TypRError::Type(TypeError::VariableNotImported(name, module, is_public, _))
                    if name == "secret_value" && module == "geo" && !*is_public
            )),
            "Expected VariableNotImported (private) error but got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_unimported_function_call_produces_variable_not_imported_error() {
        use crate::components::error_message::type_error::TypeError;
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module geo { @pub let area <- fn(r: num): num { r * r * 3.14 }; };")
            .parse_type_next();
        let context = fp.context.clone();
        let expr = parse_from_string("let y <- area(2.0);", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.get_errors().iter().any(|e| matches!(
                e,
                TypRError::Type(TypeError::VariableNotImported(name, module, is_public, _))
                    if name == "area" && module == "geo" && *is_public
            )),
            "Expected VariableNotImported error but got: {:?}",
            result.get_errors()
        );
    }

    // ==================== Opaque type tests ====================

    #[test]
    fn test_opaque_type_internal_transparent() {
        // Inside a module, opaque types are transparent — functions can use
        // operators on the underlying type.
        use crate::processes::parsing::parse_from_string;
        let expr = parse_from_string(
            "module units { @pub opaque Unit <- int; @pub let make_unit <- fn(x: int): Unit { x }; };",
            "test",
        );
        let result = typing_with_errors(&Context::default(), &expr);
        assert!(
            !result.has_errors(),
            "Module with opaque type should compile without errors, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn test_opaque_type_external_opaque() {
        // Outside the module, M::Unit resolves to the opaque alias type.
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("module units { @pub opaque Unit <- int; };")
            .parse_type_next();
        let context = fp.context.clone();

        // 5 is int; outside the module, int is NOT a subtype of opaque Unit
        let expr = parse_from_string("let x: units::Unit <- 5;", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result.has_errors(),
            "Assigning int to opaque Unit outside the module should fail"
        );
    }

    #[test]
    fn test_opaque_type_constructor_roundtrip() {
        // The module exports make_unit with return type opaque Unit.
        let fp = FluentParser::new()
            .push(
                "module units { @pub opaque Unit <- int; @pub let make_unit <- fn(x: int): Unit { x }; @pub let get_value <- fn(u: Unit): int { u }; };",
            )
            .parse_type_next();
        let context = fp.context.clone();

        // The module should export make_unit as (int) -> Unit (opaque)
        let units_type = context
            .get_type_from_variable(&Var::from_name("units"))
            .expect("units module should be in context")
            .to_module_type()
            .expect("units should have module type");
        let make_unit_type = units_type
            .get_type_from_name("make_unit")
            .expect("make_unit should be exported");
        println!("make_unit type: {:?}", make_unit_type);
        // Return type of make_unit should be opaque Unit
        if let Type::Function(_, ret, _) = make_unit_type {
            assert!(
                matches!(*ret, Type::Alias(ref name, _, true, _) if name == "Unit"),
                "Expected opaque Unit return type but got {:?}",
                ret
            );
        } else {
            panic!("Expected function type for make_unit, got {:?}", make_unit_type);
        }
    }

    #[test]
    fn test_opaque_arrow_syntax() {
        // The opaque keyword should accept both `=` and `<-`.
        use crate::processes::parsing::parse;
        let src1 = "module mo { @pub opaque Ox = int; };";
        let src2 = "module mo { @pub opaque Ox <- int; };";
        let r1 = parse(src1.into());
        let r2 = parse(src2.into());
        assert!(!r1.has_errors(), "opaque with = should parse");
        assert!(!r2.has_errors(), "opaque with <- should parse");
    }

    #[test]
    fn test_use_items_imports_into_context() {
        let module_src = "module person { @pub opaque Person <- list { name: char, age: int }; @pub let new_person <- fn(name: char, age: int): Person { :{ name: name, age: age } }; @pub let is_minor <- fn(p: Person): bool { p$age < 18 }; };";
        let fp = FluentParser::new()
            .push(module_src)
            .parse_type_next()
            .push("use person::new_person;")
            .parse_type_next();
        let ctx = fp.context.clone();
        assert!(
            ctx.get_type_from_variable(&Var::from_name("new_person")).is_ok(),
            "new_person should be in context after 'use person::new_person'"
        );
        assert!(
            ctx.get_type_from_variable(&Var::from_name("is_minor")).is_err(),
            "is_minor should NOT be in context (not imported)"
        );
    }

    #[test]
    fn test_use_full_file_simulation() {
        use crate::processes::parsing::parse_from_string;
        use crate::processes::type_checking::type_checker::TypeChecker;
        let src = r#"module person {
    @pub opaque Person <- list { name: char, age: int };
    @pub let new_person <- fn(name: char, age: int): Person { :{ name: name, age: age } };
    @pub let is_minor <- fn(p: Person): bool { p$age < 18 };
};
use person::new_person;
let p <- new_person("Anna", 32);
p"#;
        let lang = parse_from_string(src, "test_app");

        // Step 1: check module alone
        let module_expr = if let Lang::Lines { value: exprs, .. } = &lang {
            exprs[0].clone()
        } else {
            unreachable!()
        };
        let use_expr = if let Lang::Lines { value: exprs, .. } = &lang {
            exprs[1].clone()
        } else {
            unreachable!()
        };

        let ctx0 = Context::default();
        let tc_after_module = TypeChecker::new(ctx0).typing_no_panic(&module_expr);
        let ctx_after_module = tc_after_module.get_context();

        // Check person is in context
        assert!(
            ctx_after_module
                .get_type_from_variable(&Var::from_name("person"))
                .is_ok(),
            "person module should be in context after module definition"
        );

        // Check person's module type has new_person
        let person_type = ctx_after_module
            .get_type_from_variable(&Var::from_name("person"))
            .unwrap();
        let mod_type = person_type.to_module_type().expect("person should be a module type");
        let new_person_exported = mod_type.get_type_from_name("new_person");
        assert!(
            new_person_exported.is_ok(),
            "new_person should be exported by person module, got members: {:?}",
            mod_type
                .get_public_members()
                .iter()
                .map(|m| m.get_argument_str())
                .collect::<Vec<_>>()
        );

        // Step 2: check use expression updates context
        let tc_after_use = TypeChecker::new(ctx_after_module).typing_no_panic(&use_expr);
        let ctx_after_use = tc_after_use.get_context();
        assert!(
            ctx_after_use
                .get_type_from_variable(&Var::from_name("new_person"))
                .is_ok(),
            "new_person should be in context after use person::new_person"
        );

        // Step 3: check supertypes and function matching
        if let Lang::Lines { value: exprs, .. } = &lang {
            let tc0 = TypeChecker::new(Context::default());
            let tc1 = tc0.typing_helper_pub(&exprs[0]);
            let ctx_after_module = tc1.get_context();

            // Print what member_type is returned for new_person from module type
            let person_type = ctx_after_module
                .get_type_from_variable(&Var::from_name("person"))
                .unwrap();
            let mod_type = person_type.to_module_type().unwrap();
            let new_person_type = mod_type.get_type_from_name("new_person").unwrap();
            println!("new_person type from module: {:?}", new_person_type);
            println!("new_person type pretty: {}", new_person_type.pretty());
            // Check extract_types
            let extracted = new_person_type.extract_types();
            println!(
                "extracted types: {:?}",
                extracted.iter().map(|t| t.pretty()).collect::<Vec<_>>()
            );

            let tc2 = tc1.typing_helper_pub(&exprs[1]);
            let ctx_after_use = tc2.get_context();

            let anna_type = Type::Char(
                crate::components::r#type::tchar::Tchar::Val("Anna".to_string()),
                crate::components::error_message::help_data::HelpData::default(),
            );
            let char_unknown = builder::character_type_default();

            // Check if Char(Unknown) is in the graph after module
            let in_graph_after_module = ctx_after_module
                .subtypes
                .get_ordered_supertypes(&char_unknown, &ctx_after_module);
            println!(
                "supertypes of Char(Unknown) after module: {:?}",
                in_graph_after_module.iter().map(|t| t.pretty()).collect::<Vec<_>>()
            );

            // Check if Char(Unknown) is in graph after use
            let in_graph_after_use = ctx_after_use
                .subtypes
                .get_ordered_supertypes(&char_unknown, &ctx_after_use);
            println!(
                "supertypes of Char(Unknown) after use: {:?}",
                in_graph_after_use.iter().map(|t| t.pretty()).collect::<Vec<_>>()
            );

            // Check supertypes of Char(Val("Anna"))
            let supertypes = ctx_after_use
                .subtypes
                .get_ordered_supertypes(&anna_type, &ctx_after_use);
            println!(
                "supertypes of Char(Val('Anna')): {:?}",
                supertypes.iter().map(|t| t.pretty()).collect::<Vec<_>>()
            );

            // Print memory entries that are char-related
            let hierarchy = ctx_after_use.subtypes.get_hierarchy();
            let level1_lines: Vec<&str> = hierarchy
                .lines()
                .filter(|l| l.trim_start_matches(' ').starts_with("char") || *l == "  char")
                .collect();
            println!(
                "Char top-level hierarchy entries: {:?}",
                &level1_lines[..level1_lines.len().min(10)]
            );
        }
    }

    #[test]
    fn test_graph_char_subtype() {
        use crate::components::context::graph::Graph;
        let ctx = Context::default();
        let char_unknown = builder::character_type_default();
        let char_anna = builder::character_type("Anna");
        let graph = Graph::new();
        let graph = graph.add_type(char_unknown.clone(), &ctx);
        let supertypes = graph.get_ordered_supertypes(&char_anna, &ctx);
        println!(
            "After adding Char(Unknown), supertypes of Char(Val('Anna')): {:?}",
            supertypes.iter().map(|t| t.pretty()).collect::<Vec<_>>()
        );
        assert!(
            supertypes.iter().any(|t| t == &char_unknown),
            "Char(Unknown) should be a supertype of Char(Val('Anna')), got: {:?}",
            supertypes
        );
    }

    #[test]
    fn test_module_non_opaque_type_transpile() {
        // A non-opaque `type` alias in a module should NOT generate opaque/Any suffix.
        use crate::processes::type_checking::type_checker::TypeChecker;
        let fp = FluentParser::new()
            .push("module machin { @pub type Truc <- list { a: int, b: int }; @pub let get_a <- fn(t: Truc): int { t$a }; };")
            .parse_type_next();
        let context = fp.context.clone();

        // get_a exported with type should have Truc (not Any) as parameter class
        let machin_type = context
            .get_type_from_variable(&Var::from_name("machin"))
            .expect("machin should be in context")
            .to_module_type()
            .expect("machin should be a module type");
        let get_a_type = machin_type
            .get_type_from_name("get_a")
            .expect("get_a should be exported");
        println!("get_a type in module: {:?}", get_a_type);
        // The parameter should NOT be Any — it should be Truc or Record, not Any
        if let Type::Function(args, _, _) = &get_a_type {
            let param_ty = args[0].get_type();
            assert!(
                !matches!(param_ty, Type::Any(_)),
                "Parameter type of get_a should not be Any, but was {:?}",
                param_ty
            );
        } else {
            panic!("get_a should be a function type, got {:?}", get_a_type);
        }
    }

    #[test]
    fn test_record_constructor_generated() {
        let fp = FluentParser::new().push("type Point <- list { x: int, y: int };").run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Point <- function("),
            "Expected constructor function for Point, got:\n{}",
            r_code
        );
        assert!(
            r_code.contains("as.Point(x)"),
            "Expected constructor to delegate to the annotator as.Point, got:\n{}",
            r_code
        );
        assert!(
            r_code.contains("as.Point <- function(x)"),
            "Expected annotator function for Point, got:\n{}",
            r_code
        );
        assert!(
            r_code.contains("class(x) <- c(\"Point\", \"list\")"),
            "Expected S3 class annotation in annotator, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_constructor_call_syntax() {
        let fp = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .push("let p <- Point:{ x = 1, y = 2 };")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Point("),
            "Expected Point(...) call from constructor syntax, got:\n{}",
            r_code
        );
    }

    // ==================== Spread Operator Tests (RFC-TR-033) ====================

    #[test]
    fn test_constructor_spread_valid() {
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let bob <- Person:{ name = \"Bob\", age = 12 };")
            .run()
            .push("let alice <- Person:{ name = \"Alice\", ..bob };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
    }

    #[test]
    fn test_constructor_spread_explicit_field_has_priority() {
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let bob <- Person:{ name = \"Bob\", age = 12 };")
            .run()
            .push("let alice <- Person:{ name = \"Alice\", age = 99, ..bob };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("age = 99"),
            "Explicit field should win over the spread, got:\n{}",
            r_code
        );
        assert!(
            !r_code.contains("bob$age"),
            "The spread shouldn't be used for a field provided explicitly, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_constructor_call_missing_field_without_spread_errors() {
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .parse_type_next();
        let context = fp.context.clone();

        let expr = parse_from_string("let bob <- Person:{ name = \"Bob\" };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::MissingField(..)))),
            "Expected a MissingField error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_constructor_spread_type_mismatch_errors() {
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("type Robot <- list { name: char, age: int };")
            .run()
            .push("let bob <- Robot:{ name = \"Bob\", age = 12 };")
            .run();
        let context = fp.context.clone();

        let expr = parse_from_string("let alice <- Person:{ name = \"Alice\", ..bob };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::SpreadTypeMismatch(..)))),
            "Expected a SpreadTypeMismatch error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_constructor_call_duplicate_field_errors() {
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .parse_type_next();
        let context = fp.context.clone();

        let expr = parse_from_string(
            "let bob <- Person:{ name = \"Bob\", name = \"Bobby\", age = 12 };",
            "test",
        );
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::DuplicateField(..)))),
            "Expected a DuplicateField error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_constructor_spread_transpilation_reads_the_field() {
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let bob <- Person:{ name = \"Bob\", age = 12 };")
            .run()
            .push("let alice <- Person:{ name = \"Alice\", ..bob };")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("bob[[\"age\", exact = TRUE]]"),
            "Expected the missing field to be expanded to `bob[[\"age\", exact = TRUE]]`, got:\n{}",
            r_code
        );
    }

    // ============== Constructor Call Runtime Spread Tests (spread_operator2.md) ==============

    #[test]
    fn test_constructor_runtime_spread_valid() {
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let bob <- Person:{ name = \"Bob\", age = 12 };")
            .run()
            .push("let alice <- Person:{ name = \"Alice\", ...bob };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
    }

    #[test]
    fn test_constructor_runtime_spread_from_wider_record() {
        // The spread source can have MORE fields than the target record needs
        // (row-polymorphism) — unlike the static `..` spread, which requires an
        // exact alias match.
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let raw <- :{ name = \"Bob\", age = 12, extra = 1 };")
            .run()
            .push("let bob <- Person:{ ...raw };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
    }

    #[test]
    fn test_constructor_runtime_spread_missing_field_errors() {
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let partial <- :{ name = \"Bob\" };")
            .run();
        let context = fp.context.clone();

        let expr = parse_from_string("let bob <- Person:{ ...partial };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::MissingField(..)))),
            "Expected a MissingField error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_constructor_runtime_spread_transpiles_to_dot_spread_param() {
        let fp = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .push("let bob <- Person:{ name = \"Bob\", age = 12 };")
            .run()
            .push("let alice <- Person:{ name = \"Alice\", ...bob };")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Person(name = \"Alice\"") && r_code.contains(", .spread = bob)"),
            "Expected a `.spread = ...` parameter transpilation, got:\n{}",
            r_code
        );
        assert!(
            r_code.contains("typr_spread_record(explicit, .spread)"),
            "Expected the generated constructor to merge via typr_spread_record, got:\n{}",
            r_code
        );
    }

    // ==================== Record Literal Spread Tests (spread_operator2.md) ====================

    #[test]
    fn test_record_spread_bare_passthrough_type() {
        // `{ ...x }` with no override keeps x's exact type.
        let fp = FluentParser::new()
            .push("let cfg <- :{ a = 1, b = 2 };")
            .run()
            .push("let y <- :{ ...cfg };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
        match fp.get_last_type() {
            Type::Record(fields, _) => assert_eq!(fields.len(), 2),
            other => panic!("Expected Type::Record, got: {:?}", other),
        }
    }

    #[test]
    fn test_record_spread_explicit_field_overrides() {
        let fp = FluentParser::new()
            .push("let cfg <- :{ a = 1, b = 2 };")
            .run()
            .push("let y <- :{ ...cfg, b = 10, c = 3 };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
        match fp.get_last_type() {
            Type::Record(fields, _) => {
                assert_eq!(fields.len(), 3);
                let b_type = fields
                    .iter()
                    .find(|f| f.get_argument_str() == "b")
                    .map(|f| f.get_type());
                assert_eq!(b_type, Some(builder::integer_type(10)));
            }
            other => panic!("Expected Type::Record, got: {:?}", other),
        }
    }

    #[test]
    fn test_record_spread_transpiles_to_runtime_spread_call() {
        let fp = FluentParser::new()
            .push("let cfg <- :{ a = 1, b = 2 };")
            .run()
            .push("let y <- :{ ...cfg, b = 10 };")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("spread(cfg, list(b = "),
            "Expected a runtime `spread(...)` call, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_record_bare_spread_transpiles_to_passthrough() {
        let fp = FluentParser::new()
            .push("let cfg <- :{ a = 1, b = 2 };")
            .run()
            .push("let y <- :{ ...cfg };")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.trim_end().ends_with("`y` <- cfg"),
            "Expected a bare passthrough (no spread() call), got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_record_multiple_spreads_merge_sequentially() {
        let fp = FluentParser::new()
            .push("let x1 <- :{ a = 1, b = 1 };")
            .run()
            .push("let x2 <- :{ b = 2, c = 2 };")
            .run()
            .push("let merged <- :{ ...x1, ...x2 };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
        match fp.get_last_type() {
            Type::Record(fields, _) => {
                assert_eq!(fields.len(), 3);
                let b_type = fields
                    .iter()
                    .find(|f| f.get_argument_str() == "b")
                    .map(|f| f.get_type());
                assert_eq!(b_type, Some(builder::integer_type(2)));
            }
            other => panic!("Expected Type::Record, got: {:?}", other),
        }
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("spread(x1, x2)"),
            "Expected nested spread() merging the two sources, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_record_spread_of_non_record_errors() {
        use crate::processes::parsing::parse_from_string;
        let context = Context::default();
        let expr = parse_from_string("let y <- :{ ...5, a = 1 };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::SpreadNonRecord(..)))),
            "Expected a SpreadNonRecord error for spreading a non-record, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_record_spread_of_record_kinded_generic_yields_intersection() {
        // Only type-checks (not transpiles): a function returning a bare `%T`
        // hits an unrelated, pre-existing transpilation gap (no R class name
        // for a record-kinded generic), out of scope for this fix.
        let fp = FluentParser::new()
            .push("let combine <- fn(target: %T): %T { let extra <- :{ a = 1 }; :{ ...target, ...extra } };")
            .parse_type_next();
        assert_eq!(fp.get_last_log(), "The logs are empty");
    }

    #[test]
    fn test_record_spread_of_bare_record_kinded_generic_stays_generic() {
        use crate::processes::parsing::parse_from_string;
        let context = Context::default();
        let context = context.clone().push_var_type(
            Var::from_name("target"),
            Type::KindedGen(Kind::Record, "T".to_string(), HelpData::default()),
            &context,
        );
        let expr = parse_from_string("let extra <- :{ a = 1 }; :{ ...target, ...extra }", "test");
        let result = typing_with_errors(&context, &expr);
        assert_eq!(result.errors.len(), 0, "Expected no errors, got: {:?}", result.errors);
        match result.type_context.value.reduce(&context) {
            Type::Operator(TypeOperator::Intersection, t1, t2, _) => {
                assert!(
                    matches!(*t1, Type::KindedGen(Kind::Record, ref name, _) if name == "T"),
                    "Expected left side to stay the record-kinded generic, got: {:?}",
                    t1
                );
                assert!(
                    matches!(*t2, Type::Record(..)),
                    "Expected right side to be the merged concrete record, got: {:?}",
                    t2
                );
            }
            other => panic!("Expected Type::Operator(Intersection, ..), got: {:?}", other),
        }
    }

    // ==================== Self:{ ... } Constructor Tests (generic_constructor.md) ====================

    #[test]
    fn test_self_constructor_record_example() {
        // RFC §6.1: Self resolves to the first parameter's concrete type.
        let fp = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .push("let translateX <- fn(p: Point, dx: int): Point { Self:{ x = p$x + dx, ...p } };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
    }

    #[test]
    fn test_self_constructor_structural_example_keeps_alias() {
        // RFC §6.2: even with explicit field overrides + a spread, Self's
        // result type stays the declared alias (no decay to a plain Record,
        // unlike a bare `{ field = ..., ...a }`).
        let fp = FluentParser::new()
            .push("type HasTruc <- list { truc: int };")
            .run()
            .push("let incrTruc <- fn(a: HasTruc): HasTruc { Self:{ truc = a$truc + 1, ...a } };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
    }

    #[test]
    fn test_self_constructor_outside_function_errors() {
        // RFC §8.1: no enclosing function parameter to anchor Self.
        use crate::processes::parsing::parse_from_string;
        let context = Context::default();
        let expr = parse_from_string("let x <- Self:{ x = 1 };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::SelfOutsideContext(..)))),
            "Expected a SelfOutsideContext error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_self_constructor_unknown_field_errors() {
        // RFC §8.2: a field not present on Self's record.
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new().push("type HasX <- list { x: int };").run();
        let context = fp.context.clone();
        let expr = parse_from_string("let f <- fn(a: HasX): HasX { Self:{ y = 1, ...a } };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::FieldNotFound(..)))),
            "Expected a FieldNotFound error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_self_constructor_field_type_mismatch_errors() {
        // RFC §8.3: an override value incompatible with the field's declared type.
        use crate::processes::parsing::parse_from_string;
        let fp = FluentParser::new().push("type HasX <- list { x: int };").run();
        let context = fp.context.clone();
        let expr = parse_from_string("let f <- fn(a: HasX): HasX { Self:{ x = \"hello\", ...a } };", "test");
        let result = typing_with_errors(&context, &expr);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::Param(..)))),
            "Expected a Param error, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_self_constructor_transpiles_to_concrete_constructor() {
        let fp = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .push("let translateX <- fn(p: Point, dx: int): Point { Self:{ x = p$x + dx, ...p } };")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Point(x = ") && r_code.contains(".spread = p"),
            "Expected Self:{{...}} to transpile via Point's constructor with .spread = p, got:\n{}",
            r_code
        );
        assert!(
            !r_code.contains("Self("),
            "Self should never appear literally as an R function name, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_self_constructor_with_embedding_preserves_other_fields() {
        // RFC §6.4 style: Self preserves fields untouched by the override
        // (here `name`), on a type that also has an embedded field.
        let fp = FluentParser::new()
            .push("type Position <- list { x: int, y: int };")
            .run()
            .push("type Character <- list { embed coords: Position, name: char };")
            .run()
            .push(
                "let setCoords <- fn(self: Character, newCoords: Position): Character { Self:{ coords = newCoords, ...self } };",
            )
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Character(coords = newCoords, .spread = self)"),
            "Expected Self:{{...}} to preserve `name` via Character's .spread, got:\n{}",
            r_code
        );
    }

    // ==================== Union Constructor Tests ====================

    #[test]
    fn test_union_tag_constructor_parsing() {
        let res = "Color.Red".parse::<Lang>().unwrap();
        assert_eq!(res.simple_print(), "UnionConstructor(Color.Red)");
    }

    #[test]
    fn test_union_record_constructor_parsing() {
        let res = "Color.Rgb:{ r = 10, g = 20, b = 30 }".parse::<Lang>().unwrap();
        assert_eq!(res.simple_print(), "UnionConstructor(Color.Rgb)");
        if let Lang::UnionConstructor {
            union_name,
            variant_name,
            fields,
            ..
        } = &res
        {
            assert_eq!(union_name, "Color");
            assert_eq!(variant_name, "Rgb");
            assert_eq!(fields.len(), 3);
        } else {
            panic!("Expected UnionConstructor");
        }
    }

    #[test]
    fn test_union_constructor_typing() {
        let fp = FluentParser::new()
            .push("type Color <- .Red | .Blue;")
            .run()
            .push("Color.Red")
            .parse_type_next();
        let typ = fp.get_last_type();
        assert!(
            matches!(typ, Type::Alias(ref n, _, _, _) if n == "Color"),
            "Expected Color alias type, got: {}",
            typ
        );
    }

    #[test]
    fn test_union_tag_transpilation() {
        let fp = FluentParser::new()
            .push("type Color <- .Red | .Blue;")
            .run()
            .push("Color.Red")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Red()"),
            "Expected Red() in transpiled code, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_union_record_variant_transpilation() {
        let fp = FluentParser::new()
            .push("type Rgb <- list { r: int, g: int, b: int };")
            .run()
            .push("type Color <- .Red | .Blue | Rgb;")
            .run()
            .push("Color.Rgb:{ r = 10, g = 20, b = 30 }")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(r_code.contains("Rgb("), "Expected Rgb(...) call, got:\n{}", r_code);
    }

    #[test]
    fn test_union_alias_generates_tag_constructors() {
        let fp = FluentParser::new().push("type Color <- .Red | .Blue;").run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("Red <- function()"),
            "Expected Red constructor, got:\n{}",
            r_code
        );
        assert!(
            r_code.contains("Blue <- function()"),
            "Expected Blue constructor, got:\n{}",
            r_code
        );
        assert!(
            r_code.contains(r#"c("Red", "Color", "Tag", "list")"#),
            "Expected S3 class hierarchy for Red, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_union_alias_generates_record_variant_constructor() {
        let fp = FluentParser::new()
            .push("type Rgb <- list { r: int, g: int, b: int };")
            .run()
            .push("type Color <- .Red | Rgb;")
            .run();
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains(r#"class = c("Rgb", "Color", "list")"#),
            "Expected S3 class hierarchy for Rgb, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_typeconstructor_declared_record_validates() {
        use crate::processes::parsing::parse_from_string;
        let src = "typeconstructor Tibble[N] record;\n@t: Tibble[3]{ id: int, active: bool };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.display_errors().iter().any(|e| e.contains("not declared")),
            "Declared record constructor should validate, errors: {:?}",
            result.display_errors()
        );
    }

    #[test]
    fn test_vector_alias_constructor_call_typechecks() {
        use crate::processes::parsing::parse_from_string;
        let src = "type Binaire <- Vec[Any, bool];\nBinaire:[true, true, false, true];";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "Vector alias constructor call should typecheck, errors: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_vector_alias_constructor_call_element_type_mismatch() {
        use crate::processes::parsing::parse_from_string;
        let src = "type Binaire <- Vec[Any, bool];\nBinaire:[true, 1, false];";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result
                .errors
                .iter()
                .any(|e| matches!(e, TypRError::Type(TypeError::Param(..)))),
            "Expected a Param type error for a non-bool element, got: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_typeconstructor_registered_in_context() {
        use crate::components::r#type::vector_type::ConstructorCategory;
        use crate::processes::parsing::parse_from_string;
        let src = "typeconstructor Tibble[N] record;\n@t: Tibble[3]{ id: int };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        let decl = result.type_context.context.get_type_constructor("Tibble");
        assert!(
            matches!(decl, Some((_, _, ConstructorCategory::Record))),
            "Tibble should be registered as a record constructor, got {:?}",
            decl
        );
    }

    #[test]
    fn test_undeclared_record_constructor_errors() {
        use crate::processes::parsing::parse_from_string;
        let src = "@g: Ghost[2]{ x: int };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "Using an undeclared record constructor should produce an error"
        );
    }

    #[test]
    fn test_for_loop_binds_element_type() {
        // `x` must be bound to the element type of the iterable (int here),
        // so `let y: int <- x;` type-checks without error.
        use crate::processes::parsing::parse_from_string;
        let src = "for (x in [1, 2, 3]) { let y: int <- x; };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "for-loop body should type-check with `x: int`, got errors: {:?}",
            result.errors
        );
    }

    #[test]
    fn test_for_loop_body_type_error_detected() {
        // The body is type-checked: binding `x` (int) to a `char` is an error.
        use crate::processes::parsing::parse_from_string;
        let src = "for (x in [1, 2, 3]) { let z: char <- x; };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "for-loop body type error (int bound to char) should be detected"
        );
    }

    #[test]
    fn test_for_loop_non_iterable_errors() {
        // No coercion: iterating over a non-iterable value is a typing error.
        use crate::processes::parsing::parse_from_string;
        let src = "for (x in 42) { x; };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "iterating over a non-iterable (int) should produce a typing error"
        );
    }

    #[test]
    fn test_for_loop_type_is_empty() {
        // A `for` loop is a statement: its type is Unit (`Empty`).
        let fp = FluentParser::new()
            .push("for (x in [1, 2, 3]) { x; };")
            .parse_type_next();
        assert!(
            matches!(fp.get_last_type(), Type::Empty(_)),
            "for-loop should have type Empty, got: {:?}",
            fp.get_last_type()
        );
    }

    #[test]
    fn test_for_loop_array_elides_as_vec() {
        // A concrete array iterates natively: no `as_vec` is emitted.
        let r = FluentParser::new()
            .check_transpiling("for (x in [1, 2, 3]) { x; };")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(!r.contains("as_vec"), "array iteration should elide as_vec, got: {}", r);
        assert!(r.contains("for (x in"), "expected a for loop, got: {}", r);
    }

    #[test]
    fn test_for_loop_custom_iterable_desugars_to_as_vec() {
        // A custom type that provides `as_vec: (Self) -> [T]` is iterable.
        // The loop is desugared to `for (x in as_vec(it))` and `x` is bound to T.
        let r = FluentParser::new()
            .push("type Stack <- list { items: [#N, int] };")
            .run()
            .push("@as_vec: (a: Stack) -> [#N, int];")
            .run()
            .push("let s <- Stack:{ items = [1, 2, 3] };")
            .run()
            .check_transpiling("for (x in s) { let y: int <- x; };")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r.contains("as_vec(s)"),
            "custom iterable should desugar to as_vec(s), got: {}",
            r
        );
    }

    #[test]
    fn test_for_loop_non_iterable_no_as_vec() {
        // A non-iterable value is rejected: no `as_vec` desugaring is produced.
        use crate::processes::parsing::parse_from_string;
        let src = "for (x in 42) { x; };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "iterating over a non-iterable (int) should produce a typing error"
        );
    }

    #[test]
    fn test_for_loop_anonymous_record_binds_union_type() {
        // Iterating over an anonymous record binds x to the union of field types.
        let fp = FluentParser::new()
            .push("let r <- :{ x = 1, y = 2 };")
            .run()
            .push("for (item in r) { item; };")
            .parse_type_next();
        assert!(
            !fp.get_last_log().contains("WrongExpression"),
            "iterating over an anonymous record should not produce a type error, got: {}",
            fp.get_last_log()
        );
    }

    #[test]
    fn test_for_loop_named_record_alias_iterates_natively() {
        // Iterating over a named record alias (e.g. Point) emits no `as_vec` wrapper.
        let r = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .push("let p <- Point:{ x = 1, y = 2 };")
            .run()
            .check_transpiling("for (item in p) { item; };")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            !r.contains("as_vec"),
            "named record iteration should not desugar to as_vec, got: {}",
            r
        );
        assert!(
            r.contains("for (item in p)"),
            "named record iteration should emit 'for (item in p)', got: {}",
            r
        );
    }

    #[test]
    fn test_for_loop_heterogeneous_record_binds_union() {
        // Fields of different types → element type is the union; body type-checks fine.
        let fp = FluentParser::new()
            .push("let r <- :{ n = 1, s = \"hello\" };")
            .run()
            .push("for (item in r) { item; };")
            .parse_type_next();
        assert!(
            !fp.get_last_log().contains("WrongExpression"),
            "heterogeneous record iteration should not produce a type error, got: {}",
            fp.get_last_log()
        );
    }

    #[test]
    fn test_tuple_scalar_indexing() {
        let fp = FluentParser::new()
            .push("let a <- list(\"un\", \"deux\", \"trois\");")
            .run()
            .push("a[2]")
            .parse_type_next();
        let t = fp.get_last_type();
        assert!(
            matches!(t, Type::Char(..)),
            "a[2] on tuple should return char, got {:?}",
            t
        );
    }

    #[test]
    fn test_tuple_indexing_out_of_bounds() {
        use crate::processes::parsing::parse_from_string;
        let src = "let a <- list(\"un\", \"deux\"); a[5];";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "out-of-bounds tuple index should produce a typing error"
        );
    }

    #[test]
    fn test_tuple_indexing_transpilation() {
        let r = FluentParser::new()
            .push("let a <- list(\"un\", \"deux\");")
            .run()
            .push("a[1]")
            .run()
            .get_r_code();
        let code = r.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            code.contains("a[["),
            "should transpile using double-bracket indexing, got: {}",
            code
        );
    }

    // === Factor type tests (RFC-TR-014) ===

    #[test]
    fn test_factor_type_parses() {
        let t = "Factor<[3, char]>".parse::<Type>();
        assert!(t.is_ok(), "Factor<[3, char]> should parse as a type");
    }

    #[test]
    fn test_factor_constructor_stdlib() {
        let typ = FluentParser::new()
            .set_context(Context::default())
            .push(r#"factor("A", c("A", "B", "C"))"#)
            .parse_type_next()
            .get_last_type();
        assert!(
            matches!(&typ, Type::Alias(name, params, _, _) if name == "Factor" && !params.is_empty()),
            "factor(x, levels) should return Factor<L>, got: {:?}",
            typ
        );
    }

    #[test]
    fn test_factor_annotate_stdlib() {
        let typ = FluentParser::new()
            .set_context(Context::default())
            .push(r#"annotate_factor(2, c("A", "B", "C"))"#)
            .parse_type_next()
            .get_last_type();
        assert!(
            matches!(&typ, Type::Alias(name, _, _, _) if name == "Factor"),
            "annotate_factor should return Factor<L>, got: {:?}",
            typ
        );
    }

    #[test]
    fn test_factor_levels_accessor_stdlib() {
        let typ = FluentParser::new()
            .set_context(Context::default())
            .push(r#"let f <- factor("A", c("A", "B"));"#)
            .run()
            .push("levels(f)")
            .parse_type_next()
            .get_last_type();
        assert!(
            matches!(&typ, Type::Vec(..)),
            "levels(f) should return a vector type, got: {:?}",
            typ
        );
    }

    #[test]
    fn test_factor_opaque_prevents_int_coercion() {
        let fp = FluentParser::new()
            .set_context(Context::default())
            .push(r#"let f: Factor<[3, char]> <- 1;"#)
            .run();
        let log = fp.get_last_log();
        assert!(
            !log.is_empty() || {
                let t = fp.get_last_type();
                !matches!(&t, Type::Alias(name, _, _, _) if name == "Factor")
            },
            "Assigning int to Factor<L> should produce a type error or not type as Factor"
        );
    }

    // --- ExternBlock (Niveau 3) ---

    #[test]
    fn test_extern_block_typing() {
        let typ = FluentParser::new().check_typing(r##"extern (x: int, y: char) -> char r#"paste0(x, y)"#"##);
        assert_eq!(typ.pretty(), "fn(x: int, y: char) -> char");
    }

    #[test]
    fn test_extern_block_transpile() {
        let code = FluentParser::new().check_transpiling(r##"let f <- extern (x: int) -> int r#"x + 1L"#;"##);
        let r = code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(r.contains("function(x)"), "expected function(x) in: {r}");
        assert!(r.contains("x + 1L"), "expected body in: {r}");
    }

    #[test]
    fn test_extern_block_no_params() {
        let typ = FluentParser::new().check_typing(r##"extern () -> int r#"42L"#"##);
        assert_eq!(typ.pretty(), "fn() -> int");
    }

    /// A processed module must appear in `processed_modules` so subsequent
    /// `use Module::*` directives can resolve it from the cache.
    #[test]
    fn test_module_is_cached_after_eval() {
        let fp = FluentParser::new().push("module M { @pub let x <- 42; }").run();
        let ctx = fp.get_context();
        let cached = ctx.get_processed_module("M");
        assert!(
            cached.is_some(),
            "expected module M to be cached in processed_modules after eval"
        );
    }

    /// When `eval()` enters a module body, the module must be flagged as
    /// in-progress so that a circular `use` inside the body can be detected.
    #[test]
    fn test_modules_in_progress_is_set_during_eval() {
        let fp = FluentParser::new().push("module A { @pub let a <- 1; }").run();
        let ctx = fp.get_context();
        // After eval completes, module A should no longer be in-progress.
        assert!(
            !ctx.is_module_in_progress("A"),
            "module A should not be in-progress after eval completes"
        );
        // The processed cache should have module A.
        assert!(
            ctx.get_processed_module("A").is_some(),
            "expected A in processed_modules"
        );
    }

    // =====================================================================
    // Edge-case audit (audit_type_checking.md) — P0 red tests for the items
    // targeted by P1.2 (making `typing()`/`eval()` exhaustive over `Lang`).
    // Written against desired behavior; failing today confirms the gap the
    // catch-all `_ => any_type()` arm was hiding.
    // =====================================================================

    #[test]
    fn edge_na_literal_types_as_na_not_any() {
        // `NA` currently falls into typing()'s `_ => any_type()` catch-all
        // (S2/audit_type_checking.md) instead of getting its own arm like
        // `Null`/`Empty` do. It should type as `Type::NA`.
        let typ = FluentParser::new().check_typing("NA");
        assert_eq!(
            typ,
            Type::NA(typ.get_help_data()),
            "expected NA literal to type as Type::NA, got {}",
            typ.pretty()
        );
    }

    #[test]
    fn edge_while_loop_condition_must_be_boolean() {
        // `Lang::WhileLoop` has no arm in typing() at all today: it falls
        // into the catch-all, so the condition's type is never checked.
        use crate::processes::parsing::parse_from_string;
        let src = "while (1) { 1; };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "while-loop with a non-boolean condition should be a type error"
        );
    }

    #[test]
    fn edge_while_loop_body_type_error_detected() {
        // Same root cause: the body is never type-checked either, so a
        // type error inside a while-loop body is currently invisible.
        use crate::processes::parsing::parse_from_string;
        let src = "while (true) { let z: char <- 5; };";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "while-loop body type error (int bound to char) should be detected"
        );
    }

    #[test]
    fn edge_s1_undefined_variable_is_an_error() {
        // S1/audit_type_checking.md: a genuinely undefined variable used to
        // degrade silently to `Any` — no diagnostic at all.
        use crate::processes::parsing::parse_from_string;
        let src = "totally_bogus_never_declared_name;";
        let ast = parse_from_string(src, "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "reference to an undeclared variable should be a type error"
        );
    }

    #[test]
    fn edge_s1_untyped_r_builtin_still_resolves() {
        // Preloaded untyped R/JS builtin names (functions_R.txt) must keep
        // resolving without error — S1 must not regress calls to base-R
        // functions that TypR doesn't have a typed signature for.
        // `Context::default()` (not `Context::empty()`) is required here to
        // actually load the std placeholder entries.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("Position;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "reference to a preloaded untyped builtin (Position) should not be an error"
        );
    }

    fn errors_of(src: &str) -> bool {
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(src, "test.ty");
        typing_with_errors(&Context::default(), &ast).has_errors()
    }

    #[test]
    fn user_function_shadows_untyped_r_builtin_of_same_name() {
        // `double` is also a base-R name, preloaded as an untyped variadic
        // `Any` function. A typed definition must replace it, not sit beside
        // it and accept the calls the typed signature rejects.
        let def = "let double <- fn(x: int): int { x * 2 };";
        assert!(errors_of(&format!("{def} double(\"two\");")));
        assert!(!errors_of(&format!("{def} double(4);")));
    }

    #[test]
    fn shadowing_a_builtin_keeps_vectorized_calls_typed() {
        // Previously `v.double()` fell through to the builtin and came back
        // `any`, which then failed against the `Vec[3, int]` annotation.
        assert!(!errors_of(
            "let double <- fn(x: int): int { x * 2 };\
             let v: Vec[3, int] <- [1, 2, 3];\
             let w: Vec[3, int] <- v.double();"
        ));
    }

    #[test]
    fn literal_tag_payload_is_accepted_by_a_union_parameter() {
        // `.Circle(2.0)` has payload type `2.0` (a singleton); the union's
        // member says `num`. A literal is a subtype of its base.
        let def = "type Shape <- .Circle(num) | .Square(num);\
                   let id <- fn(s: Shape): Shape { s };";
        assert!(!errors_of(&format!("{def} id(.Circle(2.0));")));
        assert!(errors_of(&format!("{def} id(.Circle(\"x\"));")));
    }

    // =====================================================================
    // Phase 4 (audit_type_checking.md) — operators, control flow, assignment.
    // =====================================================================

    #[test]
    fn edge_o1_int_num_comparison_is_allowed() {
        // O1: `tc1.value == tc2.value` used to be raw `Type` equality, which
        // rejects a legitimate int/num comparison outright.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("1 < 1.5;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "comparing an int literal to a num literal should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_o1_alias_vs_underlying_comparison_is_allowed() {
        // O1: a value typed through an alias compared to a literal of the
        // underlying type used to fail because `Type::Alias` never equals
        // the reduced `Type::Integer` by raw `PartialEq`.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("type Meters <- int; let m: Meters <- 5; m == 5;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "comparing an alias value to its underlying literal type should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_o2_and_or_accept_boolean_alias() {
        // O2: `&&`/`||` checked `is_boolean()` on the un-reduced type, so an
        // alias to `bool` was rejected.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("type Flag <- bool; let f: Flag <- true; f && true;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "`&&` over a bool alias should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_o2_not_accepts_boolean_alias() {
        // O2: `!` matched `Type::Boolean` directly with no `reduce_type` first.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("type Flag <- bool; let f: Flag <- true; !f;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "`!` over a bool alias should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_o2_if_condition_accepts_boolean_alias() {
        // O2: the `if` condition also checked `is_boolean()` unreduced.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(
            "type Flag <- bool; let f: Flag <- true; if (f) { 1 } else { 2 };",
            "test.ty",
        );
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "`if` over a bool alias condition should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_c1_early_return_type_mismatch_is_detected() {
        // C1: `Lang::Return { value } => typing(context, value)` never unified
        // the early return's type with the function's declared return type —
        // only the trailing expression was checked in `function()`.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(
            "fn(x: int): int { if (x > 0) { return \"a\"; } else { 1 } };",
            "test.ty",
        );
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "returning a char from a fn declared to return int should be a type error"
        );
    }

    #[test]
    fn edge_c1_compatible_early_return_is_not_flagged() {
        // Companion to the above: a `return` whose type does match the
        // declared return type must not be a false positive.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("fn(x: int): int { if (x > 0) { return 5; } else { 1 } };", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "a `return` matching the declared return type should not error, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_c4_if_else_collapses_structurally_identical_branches() {
        // C4: an `if`/`else` whose branches have structurally identical but
        // nominally different types (a record alias vs. its own structural
        // literal) used to compare raw, un-reduced `Type` values, so it
        // built a spurious `Point | Record` union instead of collapsing to
        // one type.
        let fp = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .push("let mkp <- fn(): Point { Point:{ x = 1, y = 2 } };")
            .run()
            .push("let mkr <- fn(): list { x: int, y: int } { list { x = 3, y = 4 } };")
            .run()
            .push("let c <- true;")
            .run()
            .push("if (c) { mkp() } else { mkr() }")
            .parse_type_next();
        let result_type = fp.get_last_type();
        assert!(
            !matches!(
                result_type,
                Type::Operator(crate::components::r#type::type_operator::TypeOperator::Union, _, _, _)
            ),
            "structurally identical if/else branches should collapse, got: {:?}",
            result_type
        );
    }

    #[test]
    fn edge_i2_dynamic_index_does_not_panic_and_is_checked() {
        // I2: a non-literal index (`v[i]`) isn't one of the shapes
        // `Lang::len()` handles (Integer/Array/Vector) and used to panic the
        // whole compiler instead of type-checking. Now it must be typed
        // `int` and must not crash.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("let v <- [1, 2, 3]; let i <- 1; v[i];", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "indexing with an int-typed variable should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_i2_non_int_dynamic_index_is_an_error() {
        // Companion to the above: an index that type-checks fine but isn't
        // `int` (e.g. a `char`) must be rejected, not silently accepted.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("let v <- [1, 2, 3]; let i <- \"a\"; v[i];", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "indexing with a non-int-typed variable should be a type error"
        );
    }

    #[test]
    fn edge_i3_scalar_array_indexing_returns_real_element_type() {
        // I3: `a[1]` on an Array/Vec used to always type as `[1, int]`
        // (`Type::to_array2` hardcoded `int` and rebuilt the shape from the
        // index value instead of reading `a`'s real element type). A `char`
        // array must index to `char`, not `[1, int]`.
        let fp = FluentParser::new()
            .push(r#"let a <- ["un", "deux", "trois"];"#)
            .run()
            .push("a[1]")
            .parse_type_next();
        let t = fp.get_last_type();
        assert!(
            matches!(t, Type::Char(..)),
            "a[1] on a char array should return char, got {:?}",
            t
        );
    }

    #[test]
    fn edge_i3_scalar_array_indexing_of_int_array_returns_int() {
        // Companion: same fix must not regress the (previously accidentally
        // correct) int case.
        let fp = FluentParser::new()
            .push("let a <- [1, 2, 3];")
            .run()
            .push("a[1]")
            .parse_type_next();
        let t = fp.get_last_type();
        assert!(
            matches!(t, Type::Integer(..)),
            "a[1] on an int array should return int, got {:?}",
            t
        );
    }

    #[test]
    fn edge_i3_scalar_indexed_array_element_usable_as_typed_argument() {
        // Concrete regression from the audit: passing `a[1]` (char element)
        // into a function typed `(char) -> char` used to be rejected with a
        // bogus "Function f<[1, int]> not defined in this scope".
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(
            r#"let f <- fn(x: char): char { x }; let a <- ["un", "deux"]; f(a[1]);"#,
            "test.ty",
        );
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "a[1] (char) should be usable where a char is expected, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_g6_generic_alias_arity_survives_module_import() {
        // G6: a generic alias declared inside a module used to lose its type
        // parameter on `use M::Box;` — the exported member type carries only
        // the (already-reduced) target type, so the naive string-keyed
        // `push_alias` re-registered it with zero generics, making
        // `Box<int>` fail the (correct, G3-added) arity check with a bogus
        // "Box expects 0 type argument, found 1".
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(
            "module M { @pub type Box<T> <- list { value: T }; }; \
             use M::Box; \
             let get_value <- fn(b: Box<int>): int { b$value };",
            "test.ty",
        );
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "Box<int> from an imported generic alias should type-check, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_g6_imported_generic_alias_substitutes_field_type() {
        // Companion to the above: not just the arity check, but the actual
        // per-field substitution (T -> int) must survive the import, so a
        // field access against the wrong concrete type is still rejected.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(
            "module M { @pub type Box<T> <- list { value: T }; }; \
             use M::Box; \
             let get_value <- fn(b: Box<int>): char { b$value };",
            "test.ty",
        );
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "b.value on a Box<int> should be int, not assignable where char is declared"
        );
    }

    #[test]
    fn edge_c2_break_outside_loop_is_an_error() {
        // C2: `break`/`next` typed `Empty` unconditionally, so they were
        // accepted anywhere — including outside of any loop.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("break;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(result.has_errors(), "`break` outside of a loop should be a type error");
    }

    #[test]
    fn edge_c2_next_outside_loop_is_an_error() {
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("next;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(result.has_errors(), "`next` outside of a loop should be a type error");
    }

    #[test]
    fn edge_c2_break_inside_while_loop_is_allowed() {
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("while (true) { break; };", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "`break` inside a while-loop body should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_c2_next_inside_for_loop_is_allowed() {
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("for (x in [1, 2, 3]) { next; };", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "`next` inside a for-loop body should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn edge_a2_assign_to_undeclared_variable_is_an_error() {
        // A2: `x!;` (implicit-mutate) on a never-declared `x` used to create
        // an implicit binding silently — turns out this is already covered
        // as a side effect of S1 (`Lang::Variable` typing of the mutation
        // target now raises `UndefinedVariable`).
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("x!;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "mutating a never-declared variable should be a type error"
        );
    }

    fn has_errors(src: &str) -> bool {
        use crate::processes::parsing::parse_from_string;
        typing_with_errors(&Context::default(), &parse_from_string(src, "test.ty")).has_errors()
    }

    #[test]
    fn field_write_widens_the_literal_field_type() {
        // cases/0130: `x` must not stay `list{a: 1, b: true}` once `a` holds 5.
        let write = "let x <- list(a = 1, b = true); x$a <- 5;";
        assert!(has_errors(&format!("{write} let z: list{{a: 1, b: bool}} <- x;")));
        assert!(!has_errors(&format!("{write} let z: list{{a: int, b: bool}} <- x;")));
    }

    #[test]
    fn rigid_return_accepts_only_the_rigid() {
        // cases/0128: the caller picks the interface's concrete type, so a body
        // cannot return some other value that merely satisfies the interface.
        let prelude = "type Lovable <- interface { love: (Self) -> int }; type Cat <- list { name: char }; \
                       let love <- fn(c: Cat): int { 1 }; let tom <- Cat:{ name = \"tom\" };";
        assert!(has_errors(&format!(
            "{prelude} let f <- fn(a: Lovable): Lovable {{ tom }};"
        )));
        assert!(has_errors(&format!(
            "{prelude} let f <- fn(a: Lovable@A): Lovable@A {{ tom }};"
        )));
        assert!(!has_errors(&format!(
            "{prelude} let f <- fn(a: Lovable@A): Lovable@A {{ a }};"
        )));
        // A generic inside a literal vector keeps its rigid (`[a]` with `a: T`).
        assert!(!has_errors("let f <- fn(a: T): [1, T] { [a] };"));
    }

    fn error_codes(src: &str) -> Vec<&'static str> {
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string(src, "test.ty");
        typing_with_errors(&Context::default(), &ast)
            .get_errors()
            .iter()
            .map(|e| match e {
                TypRError::Type(t) => t.code(),
                _ => "other",
            })
            .collect()
    }

    #[test]
    fn record_bound_body_reads_updates_and_copies_the_parameter() {
        // record_bound_generics RFC, step 4: the body works on the caller's record.
        for body in ["x", "x$a <- 0; x", "let n <- x$a; x", "list(...x, a = x$a * 2)"] {
            let src = format!("let f <- fn(x: list{{a: int}}): list{{a: int}} {{ {body} }};");
            assert!(!has_errors(&src), "{src}");
        }
    }

    #[test]
    fn record_bound_body_cannot_return_a_new_record() {
        let src = "let f <- fn(x: list{a: int}): list{a: int} { list(a = 2) };";
        assert_eq!(error_codes(src), vec!["T055"]);
        // An early `return` is held to the same bar.
        let src = "let f <- fn(x: list{a: int}): list{a: int} { return list(a = 2); x };";
        assert_eq!(error_codes(src), vec!["T055"]);
        // An override outside the bound loses the caller's type.
        assert!(has_errors(
            "let f <- fn(x: list{a: int}): list{a: int} { list(...x, c = 1) };"
        ));
    }

    #[test]
    fn record_bound_body_only_knows_the_written_fields() {
        assert!(has_errors("let f <- fn(x: list{a: int}): list{a: int} { x$zz; x };"));
    }

    #[test]
    fn exact_return_accepts_a_literal_and_refuses_an_open_record() {
        assert!(!has_errors(
            "let f <- fn(x: list{a: int}): exact list{a: int} { list(a = 0) };"
        ));
        let src = "let f <- fn(x: list{a: int}): exact list{a: int} { x };";
        assert_eq!(error_codes(src), vec!["T056"]);
        // A literal with an extra field is not exactly `list{a: int}`.
        assert!(has_errors(
            "let f <- fn(x: list{a: int}): exact list{a: int} { list(a = 0, b = 1) };"
        ));
    }

    #[test]
    fn exact_value_fields_are_readable() {
        let f = "let f <- fn(x: list{a: int}): exact list{a: int} { list(a = 0) };\n";
        assert!(!has_errors(&format!(
            "{f}let r <- f(list(a = 1, b = true));\nlet n: int <- r$a;"
        )));
        // closed: the caller's extra field is gone
        assert!(has_errors(&format!(
            "{f}let r <- f(list(a = 1, b = true));\nlet m <- r$b;"
        )));
    }

    #[test]
    fn record_literal_flows_into_an_exact_slot() {
        let g = "let g <- fn(x: exact list{a: int}): int { x$a };\n";
        assert!(!has_errors(&format!("{g}let z <- g(list(a = 1));")));
        assert!(has_errors(&format!("{g}let z <- g(list(a = 1, b = true));")));
        // an open variable is not closed
        assert!(has_errors(&format!("{g}let v <- list(a = 1);\nlet z <- g(v);")));
        assert!(!has_errors("let z: exact list{a: int} <- list(a = 1);"));
        assert!(has_errors("let z: exact list{a: int} <- list(a = 1, b = 2);"));
    }

    #[test]
    fn edge_d1_dataframe_matching_column_lengths_is_allowed() {
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("data_frame(a = [1, 2, 3], b = [4, 5, 6]);", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            !result.has_errors(),
            "DataFrame columns of matching length should be allowed, got: {:?}",
            result.get_errors()
        );
    }

    #[test]
    fn constructed_dataframe_matches_its_annotation() {
        // Case 0089: the constructor stored each column as `[N, T]` while an
        // annotation stores `T`, so no annotation could ever accept it.
        use crate::processes::parsing::parse_from_string;
        let ok = parse_from_string(
            "let d: df[2]{a: int, b: char} <- data_frame(a = [1, 2], b = [\"x\", \"y\"]);",
            "test.ty",
        );
        let result = typing_with_errors(&Context::default(), &ok);
        assert!(!result.has_errors(), "got: {:?}", result.get_errors());

        let wrong_column = parse_from_string("let d: df[2]{a: char} <- data_frame(a = [1, 2]);", "test.ty");
        assert!(typing_with_errors(&Context::default(), &wrong_column).has_errors());

        let wrong_height = parse_from_string("let d: df[3]{a: int} <- data_frame(a = [1, 2]);", "test.ty");
        assert!(typing_with_errors(&Context::default(), &wrong_height).has_errors());
    }

    #[test]
    fn dataframe_and_vector_of_records_are_distinct_kinds() {
        // `Vec` kinds were ignored at subtyping: a data frame was accepted
        // where `[N, list{..}]` is expected, and the reverse.
        use crate::processes::parsing::parse_from_string;
        let df_as_vec = parse_from_string(
            "let d <- data_frame(a = [1, 2]);\nlet v: [2, list{a: int}] <- d;",
            "test.ty",
        );
        assert!(typing_with_errors(&Context::default(), &df_as_vec).has_errors());

        let vec_as_df = parse_from_string(
            "let w: [2, list{a: int}] <- [:{a = 1}, :{a = 2}];\nlet e: df[2]{a: int} <- w;",
            "test.ty",
        );
        assert!(typing_with_errors(&Context::default(), &vec_as_df).has_errors());

        let df_as_df = parse_from_string(
            "let d <- data_frame(a = [1, 2]);\nlet e: df[2]{a: int} <- d;",
            "test.ty",
        );
        assert!(!typing_with_errors(&Context::default(), &df_as_df).has_errors());
    }

    #[test]
    fn edge_d1_dataframe_column_length_mismatch_is_an_error() {
        // D1 (audit_type_checking.md, Phase 5): column lengths were never
        // compared against each other before.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("data_frame(a = [1, 2, 3], b = [4, 5]);", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "DataFrame columns with mismatched lengths should be a type error"
        );
    }

    #[test]
    fn edge_d1_dataframe_non_vector_column_is_an_error() {
        // D1: a non-vector column used to silently give the DataFrame's
        // index type `Any` instead of raising an error.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("data_frame(a = [1, 2, 3], b = 5);", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(
            result.has_errors(),
            "a non-vector DataFrame column should be a type error"
        );
    }

    #[test]
    fn edge_c3_lines_single_statement_retains_binding() {
        // C3 (audit_type_checking.md §3): a file with exactly one top-level
        // statement was claimed to lose that statement's bindings via the
        // `Lang::Lines` `exprs.len() == 1` fast path (`tc.context` was said
        // to be discarded in favor of the pre-statement `context`). Current
        // code already threads `tc.context` through (see the fast path a few
        // lines above `Lang::Lines { .. } if exprs.len() == 1`), so this is a
        // regression guard confirming the claim no longer holds.
        use crate::processes::parsing::parse_from_string;
        let ast = parse_from_string("let x <- 5;", "test.ty");
        let result = typing_with_errors(&Context::default(), &ast);
        assert!(!result.has_errors());
        let types = result.get_context().get_types_from_name("x");
        assert!(
            !types.is_empty(),
            "single top-level statement should still bind its variable"
        );
    }

    // ---- Phase 6 item 3 (audit_type_checking.md): CI guard against future
    // silent-`Any` regressions. These read this file's own source rather
    // than exercising the type-checker, so they catch a *reintroduced*
    // catch-all even before anyone writes a test that would trip over it.

    /// This file's own source, cut off right before `#[cfg(test)] mod
    /// tests`. Without the cutoff, `include_str!` pulls in this very test
    /// module too — so the guard tests' own string literals (e.g. the
    /// `"any_type()"` pattern they search for) would inflate the counts
    /// they're trying to measure, checking against themselves.
    fn production_source() -> &'static str {
        let source = include_str!("mod.rs");
        &source[..source.find("#[cfg(test)]").unwrap()]
    }

    #[test]
    fn guard_any_type_call_count_is_tracked() {
        // `any_type()` is the dominant silent-degradation footgun in this
        // file (S1-S3). This isn't a ban — sometimes `Any` really is the
        // correct type — but every new call site should be a conscious
        // choice made in review, not an accident that slips in unnoticed.
        // Bump BASELINE *and* explain why in the same commit if a new call
        // is genuinely needed.
        //
        // 16 -> 19 (audit_type_checking.md U1, Phase 9): three new
        // `any_type()` calls in the `Lang::UnionConstructor` typing arm, each
        // paired with a pushed `TypeError` (AliasNotFound /
        // TagFieldConstructorNotSupported / UnknownUnionVariant) — never a
        // silent fallback, always an error-carrying result type.
        //
        // 19 -> 21 (RFC 0028): `Lang::RFunction` is now typed as a function
        // of `n` `Any` parameters returning `Any`, instead of the old
        // `Type::UnknownFunction` placeholder — this is the RFC's whole
        // point (an untyped R function becomes callable, unchecked), not a
        // silent degradation: the call site still gets a real `Type::Function`
        // with the right arity, and the `Any` boundary is the documented,
        // intentional cost of the escape hatch (see rfcs/0028).
        //
        // 21 -> 23 (refined_types_plan.md, phase 7): vector indexing/comparison
        // results (`v[mask]`, `v[a:f(x)]`, `u > w` with lengths that differ)
        // carry `Any` in the *length slot* of `Type::Vec` — that is TypR's
        // "length unknown" marker (`[int]` is `Vec(_, Any, int)`), not a
        // degraded element type.
        //
        // 24 -> 25 (RFC-0000-custom-operators): an undefined operator is typed `Any`,
        // always with a pushed `OperatorNotDefined` error.
        const BASELINE: usize = 25;
        let count = production_source().matches("any_type()").count();
        assert!(
            count <= BASELINE,
            "any_type() call count in mod.rs grew from {BASELINE} to {count} — if this is \
             intentional, bump BASELINE here and explain why in the commit message \
             (audit_type_checking.md Phase 6 item 3)"
        );
    }

    #[test]
    fn guard_no_new_wildcard_any_type_fallback() {
        // A `_ => any_type()` / `_ => unknown_function_type()` arm defeats
        // the exhaustive-match guard Phase 1 installed on eval()/typing()
        // (S2/S3): it would silently swallow any *future* Lang variant
        // instead of forcing a compile error. The baseline covers the one
        // pre-existing, narrow, unrelated instance: array negative-indexing's
        // inner `match &typ1 { Vec(..) => .., _ => any_type() }` fallback.
        const BASELINE: usize = 1;
        let source = production_source();
        let count = source.matches("_ => any_type()").count()
            + source.matches("_ => builder::any_type()").count()
            + source.matches("_ => unknown_function_type()").count()
            + source.matches("_ => builder::unknown_function_type()").count();
        assert!(
            count <= BASELINE,
            "a new `_ => any_type()`-style wildcard fallback appeared in mod.rs ({count} vs \
             baseline {BASELINE}) — if it's inside eval()'s or typing()'s central Lang match, \
             this likely reintroduces the S2/S3 silent-Any bug; if it's a narrow, unrelated \
             inner match, bump BASELINE and say why (audit_type_checking.md Phase 6 item 3)"
        );
    }

    #[test]
    fn guard_central_dispatchers_stay_exhaustive_matches() {
        // Phase 1 replaced the old bare `_ => any_type()` / `_ =>
        // unknown_function_type()` catch-alls in eval()/typing() with an
        // explicit list of every remaining Lang variant, specifically so the
        // compiler forces a decision whenever a new variant is added. These
        // comment anchors document that choice; their disappearance would
        // mean someone collapsed the match back into a wildcard.
        let source = include_str!("mod.rs");
        assert!(
            source.contains("provably unreachable today"),
            "eval()'s exhaustive-match explanation (S3 guard) seems to have been removed \
             from mod.rs — verify eval() still matches every Lang variant explicitly"
        );
        assert!(
            source.contains("never a live input to typing()"),
            "typing()'s exhaustive-match explanation (S2 guard) seems to have been removed \
             from mod.rs — verify typing() still matches every Lang variant explicitly"
        );
    }
}
