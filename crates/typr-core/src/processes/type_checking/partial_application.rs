use crate::components::error_message::type_error::Explained;
use crate::components::language::argument_value::ArgumentValue;
use crate::components::r#type::type_system::TypeSystem;
use crate::processes::type_checking::typing;
use crate::processes::type_checking::ArgumentType;
use crate::processes::type_checking::Context;
use crate::processes::type_checking::HelpData;
use crate::processes::type_checking::Lang;
use crate::processes::type_checking::TypRError;
use crate::processes::type_checking::Type;
use crate::processes::type_checking::TypeContext;
use crate::processes::type_checking::TypeError;
use crate::processes::type_checking::Var;
use crate::utils::builder;

/// `\f(arg1 = val1, ...)` (RFC partial_application.md). `arguments` holds
/// only the fixed `Lang::KeyValue` entries; every parameter of `f` not named
/// there becomes a hole, in `f`'s original parameter order. Desugars into a
/// `Lang::Function { parameters: holes, body: f(holes_and_fixed_in_order) }`
/// and re-enters `typing()` on it, so the rest of the pipeline (defaults,
/// variadics, transpilation) is handled by the ordinary `Lang::Function` path
/// — `PartialApp` never survives past this point.
pub fn partial_application(
    context: &Context,
    expr: &Lang,
    function: &Lang,
    arguments: &[Lang],
    h: &HelpData,
) -> TypeContext {
    let Some(var) = Var::from_language(function.clone()) else {
        return TypeContext::new(builder::any_type(), expr.clone(), context.clone())
            .with_errors(vec![TypRError::Type(TypeError::WrongExpression(h.clone()))]);
    };

    let fixed = fixed_arguments(arguments);

    // `\f<Type>(arg = val)` — when a type annotation is present, restrict to
    // overloads whose first parameter type matches the annotation. Mirrors how
    // `f<Type>(value)` forces a specific S3 implementation at call sites.
    let forced_type = var.get_type();
    let is_forced = !matches!(forced_type, Type::Empty(_));

    let signatures = context.get_types_from_name(&var.get_name());
    // First parameter type of every function signature bound to this name.
    let receivers: Vec<Type> = signatures
        .iter()
        .filter_map(|t| match t {
            Type::Function(params, _, _) => Some(params.first().map(|p| p.get_type())),
            _ => None,
        })
        .flatten()
        .collect();
    let has_signature = signatures.iter().any(|t| matches!(t, Type::Function(..)));

    if let Some(receivers) = open_receivers(context, expr) {
        let list = receivers
            .iter()
            .map(|t| format!("`{}`", t.pretty()))
            .collect::<Vec<_>>()
            .join(", ");
        let name = var.get_name();
        return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![
            TypRError::Type(TypeError::PartialNeedsTurbofish(Explained::new(
                format!("'{name}' has several overloads, and its first parameter is left open"),
                format!("Could be the overload for {list}"),
                format!("Choose one: `\\{name}<{}>(...)`.", receivers[0].pretty()),
                h,
            ))),
        ]);
    }

    let fitting = fitting_signatures(context, &var, &fixed);
    let candidate = fitting
        .iter()
        .find(|(params, _)| fixed_values_fit(context, params, &fixed))
        .or(fitting.first())
        .cloned();

    let Some((params, ret_ty)) = candidate else {
        return record_constructor_partial_application(context, expr, &var, &fixed, h).unwrap_or_else(|| {
            let error = if !has_signature {
                TypeError::FunctionNotFound(var)
            } else if is_forced && !receivers.contains(&forced_type) {
                TypeError::NoDispatchImplementation(var.get_name(), forced_type, receivers, h.clone())
            } else {
                let names = fixed.iter().map(|(k, _)| k.clone()).collect();
                TypeError::PartialUnknownParameter(var.get_name(), names, h.clone())
            };
            TypeContext::new(builder::any_type(), expr.clone(), context.clone())
                .with_errors(vec![TypRError::Type(error)])
        });
    };

    // Lifting needs every argument: it belongs to the call that completes this
    // one, so a vector can't be fixed where a scalar is expected.
    let lifted = fixed.iter().find_map(|(key, value)| {
        let param = params.iter().find(|p| p.get_argument_str() == *key)?.get_type();
        let typ = typing(context, value).value.reduce(context);
        let elem = typ.vec_elem()?;
        let is_scalar = !matches!(param.reduce(context), Type::Vec(..));
        (is_scalar && !typ.is_subtype_raw(&param, context) && elem.is_subtype_raw(&param, context))
            .then(|| (key.clone(), param, typ.clone()))
    });
    if let Some((key, param, typ)) = lifted {
        return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![
            TypRError::Type(TypeError::PartialLift(Explained::new(
                format!("'{key}' takes `{}`, not `{}`", param.pretty(), typ.pretty()),
                "A partial application is not lifted over a vector",
                format!(
                    "Write a full call, or a lambda: `\\(x) {}(x, {key} = ...)`.",
                    var.get_name()
                ),
                h,
            ))),
        ]);
    }

    // A fixed value is evaluated inside the generated closure, so a name it
    // reads must not also be one of the closure's parameters.
    let holes: Vec<String> = params
        .iter()
        .map(|p| p.get_argument_str())
        .filter(|name| !fixed.iter().any(|(k, _)| k == name))
        .collect();
    let captured = fixed.iter().find_map(|(key, value)| {
        let value = serde_json::to_value(value).ok()?;
        holes
            .iter()
            .find(|hole| reads_variable(&value, hole))
            .map(|hole| (key.clone(), hole.clone()))
    });
    if let Some((argument, hole)) = captured {
        return TypeContext::new(builder::any_type(), expr.clone(), context.clone()).with_errors(vec![
            TypRError::Type(TypeError::PartialCapture(argument, hole, h.clone())),
        ]);
    }

    let mut hole_params: Vec<ArgumentType> = Vec::new();
    let mut call_args: Vec<Lang> = Vec::new();
    for param in &params {
        let name = param.get_argument_str();
        match fixed.iter().find(|(k, _)| k == &name) {
            Some((_, value)) => call_args.push(value.clone()),
            None => {
                // `related_type` is left `Empty`, like an ordinarily-parsed
                // bare variable reference (the parser never knows a
                // variable's type up front) — its real type is resolved via
                // context lookup during typing regardless. Pre-filling it
                // with a concrete type here would instead make the R
                // transpiler's `Var::display_type` append a `.classname`
                // suffix to this reference (e.g. `c` -> `c.integer`) that
                // the closure's own parameter declaration doesn't carry,
                // producing a "object not found" error at R runtime.
                call_args.push(Lang::Variable {
                    name: name.clone(),
                    is_opaque: false,
                    related_type: Type::Empty(h.clone()),
                    help_data: h.clone(),
                });
                hole_params.push(param.clone());
            }
        }
    }

    let body = Lang::FunctionApp {
        identifier: Box::new(function.clone()),
        arguments: call_args,
        help_data: h.clone(),
    };

    let desugared = Lang::Function {
        parameters: hole_params,
        return_type: ret_ty,
        body: Box::new(body),
        help_data: h.clone(),
    };

    typing(context, &desugared)
}

/// The fixed arguments of a partial application, as `(parameter, value)`.
fn fixed_arguments(arguments: &[Lang]) -> Vec<(String, Lang)> {
    arguments
        .iter()
        .filter_map(|a| match a {
            // `key_value`'s parser captures trailing whitespace in the key span
            // (`recognize(variable)`, where `variable` consumes trailing
            // `multispace0` as part of its own token) — trim before comparing
            // against parameter names.
            Lang::KeyValue { key, value, .. } => Some((key.trim().to_string(), (**value).clone())),
            _ => None,
        })
        .collect()
}

/// The signatures of `var` that have every fixed parameter, restricted to the
/// one a turbofish names.
fn fitting_signatures(context: &Context, var: &Var, fixed: &[(String, Lang)]) -> Vec<(Vec<ArgumentType>, Type)> {
    let forced_type = var.get_type();
    context
        .get_types_from_name(&var.get_name())
        .into_iter()
        .filter_map(|t| match t {
            Type::Function(params, ret, _) => {
                let forced_ok = matches!(forced_type, Type::Empty(_))
                    || params.first().is_some_and(|p| p.get_type() == forced_type);
                let names: Vec<String> = params.iter().map(|p| p.get_argument_str()).collect();
                (forced_ok && fixed.iter().all(|(k, _)| names.contains(k))).then_some((params, *ret))
            }
            _ => None,
        })
        .collect()
}

fn fixed_values_fit(context: &Context, params: &[ArgumentType], fixed: &[(String, Lang)]) -> bool {
    fixed.iter().all(|(key, value)| {
        params
            .iter()
            .find(|p| p.get_argument_str() == *key)
            .is_some_and(|p| typing(context, value).value.is_subtype_raw(&p.get_type(), context))
    })
}

/// For `\f(k = v)` with no turbofish, an overloaded `f` and an open first
/// parameter: the first parameter types it could be for, when there are several.
pub fn open_receivers(context: &Context, expr: &Lang) -> Option<Vec<Type>> {
    let Lang::PartialApp {
        function, arguments, ..
    } = expr
    else {
        return None;
    };
    let var = Var::from_language((**function).clone())?;
    let is_overloaded = context.overloads_of(&var.get_name()).nth(1).is_some();
    if !is_overloaded || !matches!(var.get_type(), Type::Empty(_)) {
        return None;
    }
    let fixed = fixed_arguments(arguments);
    let mut receivers: Vec<Type> = Vec::new();
    for (params, _) in fitting_signatures(context, &var, &fixed) {
        let first = params.first()?;
        let is_open = !fixed.iter().any(|(k, _)| *k == first.get_argument_str());
        let is_new = !receivers.iter().any(|r| r.pretty() == first.get_type().pretty());
        if is_open && is_new && fixed_values_fit(context, &params, &fixed) {
            receivers.push(first.get_type());
        }
    }
    (receivers.len() > 1).then_some(receivers)
}

/// The partial application `expr` with the turbofish `<receiver>` added.
pub fn with_receiver(expr: &Lang, receiver: &Type) -> Option<Lang> {
    let Lang::PartialApp {
        function,
        arguments,
        help_data,
    } = expr
    else {
        return None;
    };
    let var = Var::from_language((**function).clone())?;
    Some(Lang::PartialApp {
        function: Box::new(var.set_type_raw(receiver.clone()).to_language()),
        arguments: arguments.clone(),
        help_data: help_data.clone(),
    })
}

/// Whether the serialized expression contains a `Lang::Variable` called `name`.
fn reads_variable(value: &serde_json::Value, name: &str) -> bool {
    use serde_json::Value;
    match value {
        Value::Object(map) => {
            let is_it = map
                .get("Variable")
                .and_then(|v| v.get("name"))
                .and_then(Value::as_str)
                .is_some_and(|n| n.trim() == name);
            // In `object$field` the field (`lhs`) is not a variable read.
            if let Some(access) = map.get("Operator").filter(|op| op["operator"].get("Dollar").is_some()) {
                return reads_variable(&access["rhs"], name);
            }
            is_it || map.values().any(|v| reads_variable(v, name))
        }
        Value::Array(items) => items.iter().any(|v| reads_variable(v, name)),
        _ => false,
    }
}

/// Fallback for `\TypeName:{ field = val, ... }` (records-only — see the
/// scoping note in `partial_application` above's RFC). `var`'s name must
/// resolve, via aliasing, to a `Type::Record` rather than a `Type::Function`
/// — record constructors aren't registered as callable `Type::Function`s in
/// the typing context (they're generated directly in the R output), so this
/// is a separate lookup rather than another arm of the function-candidate
/// `find_map` above. Mirrors the function-call path: holes are every
/// declared field not named in `fixed`, in the record's declared order;
/// `desugared`'s body is a `Lang::ConstructorCall` instead of a
/// `Lang::FunctionApp`, then re-enters `typing()` so the rest of the
/// constructor pipeline (field validation, casts) runs unchanged.
fn record_constructor_partial_application(
    context: &Context,
    expr: &Lang,
    var: &Var,
    fixed: &[(String, Lang)],
    h: &HelpData,
) -> Option<TypeContext> {
    let record_fields = match context.get_type_from_aliases(var)?.reduce(context) {
        Type::Record(fields, _) => fields.into_iter().collect::<Vec<_>>(),
        _ => return None,
    };

    let names: Vec<String> = record_fields.iter().map(|f| f.get_argument_str()).collect();
    if !fixed.iter().all(|(k, _)| names.contains(k)) {
        return None;
    }

    let mut hole_params: Vec<ArgumentType> = Vec::new();
    let mut call_fields: Vec<ArgumentValue> = Vec::new();
    for field in &record_fields {
        let name = field.get_argument_str();
        match fixed.iter().find(|(k, _)| k == &name) {
            Some((_, value)) => call_fields.push(ArgumentValue(name, value.clone())),
            None => {
                // Same `Empty` rationale as the function-call path above.
                call_fields.push(ArgumentValue(
                    name.clone(),
                    Lang::Variable {
                        name: name.clone(),
                        is_opaque: false,
                        related_type: Type::Empty(h.clone()),
                        help_data: h.clone(),
                    },
                ));
                hole_params.push(field.clone());
            }
        }
    }

    let body = Lang::ConstructorCall {
        module_path: vec![],
        type_name: var.get_name(),
        fields: call_fields,
        spread: None,
        spreads: vec![],
        help_data: h.clone(),
    };

    let desugared = Lang::Function {
        parameters: hole_params,
        return_type: Type::Alias(var.get_name(), vec![], false, h.clone()),
        body: Box::new(body),
        help_data: h.clone(),
    };

    Some(typing(context, &desugared))
}

#[cfg(test)]
mod tests {
    use crate::components::error_message::help_data::HelpData;
    use crate::components::r#type::argument_type::ArgumentType;
    use crate::utils::builder;
    use crate::utils::fluent_parser::FluentParser;
    use crate::Type;

    /// Regression guard: `partial_application` (parser) must not shadow the
    /// pre-existing `\(params) body` lambda syntax — both start with `\`.
    #[test]
    fn test_existing_lambda_syntax_still_parses() {
        use crate::Lang;
        let r: Lang = "\\(x, y) x + y".parse().unwrap();
        match r {
            Lang::Lambda { .. } => {}
            other => panic!("expected Lambda, got {:?}", other),
        }
    }

    #[test]
    fn test_partial_application_basic_type() {
        let res = FluentParser::new()
            .push("let add <- fn(x: int, y: int): int { x + y };")
            .run()
            .check_typing("\\add(x = 2)");
        let expected = Type::Function(
            vec![ArgumentType::new("y", &builder::integer_type_default())],
            Box::new(builder::integer_type_default()),
            HelpData::default(),
        );
        assert_eq!(res, expected);
    }

    #[test]
    fn test_partial_application_multiple_holes() {
        let res = FluentParser::new()
            .push("let move <- fn(obj: char, to: int, duration: int): char { obj };")
            .run()
            .check_typing("\\move(to = 5)");
        let expected = Type::Function(
            vec![
                ArgumentType::new("obj", &builder::character_type_default()),
                ArgumentType::new("duration", &builder::integer_type_default()),
            ],
            Box::new(builder::character_type_default()),
            HelpData::default(),
        );
        assert_eq!(res, expected);
    }

    #[test]
    fn test_partial_application_transpiles_to_function_call() {
        let r_code = FluentParser::new()
            .push("let add <- fn(x: int, y: int): int { x + y };")
            .run()
            .check_transpiling("\\add(x = 2)");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("function(y) add(") && r_str.contains("y"),
            "expected a generated single-hole function calling add(...), got: {}",
            r_str
        );
    }

    #[test]
    fn test_partial_application_no_holes_left_zero_arity() {
        let res = FluentParser::new()
            .push("let add <- fn(x: int, y: int): int { x + y };")
            .run()
            .check_typing("\\add(x = 2, y = 3)");
        let expected = Type::Function(vec![], Box::new(builder::integer_type_default()), HelpData::default());
        assert_eq!(res, expected);
    }

    #[test]
    fn test_partial_constructor_application_basic_type() {
        let res = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .check_typing("\\Point:{ x = 0 }");
        let expected = Type::Function(
            vec![ArgumentType::new("y", &builder::integer_type_default())],
            Box::new(Type::Alias("Point".to_string(), vec![], false, HelpData::default())),
            HelpData::default(),
        );
        assert_eq!(res, expected);
    }

    #[test]
    fn test_partial_constructor_application_transpiles_to_constructor_call() {
        let r_code = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .check_transpiling("\\Point:{ x = 0 }");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("function(y)") && r_str.contains("Point(") && r_str.contains("x = 0"),
            "expected a generated single-hole function calling Point(...), got: {}",
            r_str
        );
    }

    #[test]
    fn test_partial_application_with_type_target_selects_right_overload() {
        // Two overloads of `compute`: one for int, one for num. `\compute<num>(x = 1.0)`
        // must pick the num overload and leave `y: num` as the hole.
        // Uses `let` (not `@`) so parameter names are preserved in the context.
        let res = FluentParser::new()
            .push("let compute <- fn(x: int, y: int): int { x + y };")
            .run()
            .push("let compute <- fn(x: num, y: num): num { x + y };")
            .run()
            .check_typing("\\compute<num>(x = 1.0)");
        let expected = Type::Function(
            vec![ArgumentType::new("y", &builder::number_type())],
            Box::new(builder::number_type()),
            HelpData::default(),
        );
        assert_eq!(res, expected);
    }

    #[test]
    fn test_partial_application_with_type_target_transpiles_correctly() {
        let r_code = FluentParser::new()
            .push("let compute <- fn(x: int, y: int): int { x + y };")
            .run()
            .push("let compute <- fn(x: num, y: num): num { x + y };")
            .run()
            .check_transpiling("\\compute<num>(x = 1.0)");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("function(y)") && r_str.contains("compute"),
            "expected a single-hole closure calling compute<num>(...), got: {}",
            r_str
        );
    }

    fn error_codes(definitions: &str, expression: &str) -> Vec<String> {
        use crate::components::context::Context;
        use crate::processes::parsing::parse_from_string;
        let code = format!("{definitions}\n{expression}");
        let ast = parse_from_string(&code, "test");
        crate::typing_with_errors(&Context::default(), &ast)
            .errors
            .iter()
            .filter_map(|e| match e {
                crate::TypRError::Type(e) => Some(e.code().to_string()),
                _ => None,
            })
            .collect()
    }

    const SCALE: &str = "let scale <- fn(x: int, val: int): int { x * val };";

    #[test]
    fn test_partial_application_unknown_forced_type() {
        assert!(error_codes(SCALE, "\\scale<char>(val = 3);").contains(&"T043".to_string()));
    }

    #[test]
    fn test_partial_application_unknown_parameter() {
        assert!(error_codes(SCALE, "\\scale<int>(zzz = 3);").contains(&"T075".to_string()));
    }

    #[test]
    fn test_partial_application_rejects_captured_value() {
        let definitions = format!("{SCALE}\nlet x <- 10;");
        assert!(error_codes(&definitions, "\\scale(val = x + 1);").contains(&"T076".to_string()));
        assert!(error_codes(SCALE, "let val <- 3;\n\\scale(val = val);").is_empty());
        let record = format!("{SCALE}\ntype Pt <- list {{ x: int }};\nlet p <- Pt:{{ x = 1 }};");
        assert!(error_codes(&record, "\\scale(val = p$x);").is_empty());
    }
}
