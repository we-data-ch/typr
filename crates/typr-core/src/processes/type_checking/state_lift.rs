//! Embedded State method lifting (rfcs/0000-state-method-lifting.md).
//!
//! `embed State<T>::*;` (or `::{a, b};`) lets the `T -> T` methods of `T` be
//! called on a `State<T>`. No function is generated and no runtime class is
//! added: a lifted call `m(s, a...)` is rewritten, at the call site, into
//!
//! ```text
//! update(s, fn(typr_state_value: T): T { m(typr_state_value, a...) })
//! ```
//!
//! The typed AST does not survive inside function bodies, so the type checker
//! ([`resolve_lifted_call`]) records each lifted call site in the context, and
//! the R transpiler and the IR lowering replay the same rewrite from that record
//! ([`recorded_call`]).

use std::sync::Arc;
use std::sync::Mutex;
use std::sync::MutexGuard;

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::Type;
use crate::processes::type_checking::let_expression::collect_undefined_aliases;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::typing;
use crate::processes::type_checking::TypeContext;

/// The stdlib API of `State` (`configs/std/state.ty`), which a lift never replaces.
const STATE_NATIVES: [&str; 7] = ["state", "get", "set", "update", "version", "map", "derive"];

/// Name of the parameter of the closure passed to `update`.
const INNER: &str = "typr_state_value";

/// `T` when `typ` is `State<T>`.
pub fn state_inner(typ: &Type) -> Option<&Type> {
    match typ {
        Type::Alias(name, params, _, _) if name == "State" && params.len() == 1 => params.first(),
        _ => None,
    }
}

/// Whether a value of type `actual` is a `declared` for the purpose of lifting.
/// Aliases are nominal (two records with the same fields stay distinct).
fn same_type(context: &Context, declared: &Type, actual: &Type) -> bool {
    match (declared, actual) {
        (Type::Alias(n1, p1, _, _), Type::Alias(n2, p2, _, _)) => n1 == n2 && p1 == p2,
        _ => {
            declared == actual
                || reduce_type(context, declared).generalize() == reduce_type(context, actual).generalize()
        }
    }
}

/// A call site the checker resolved to a lifted method.
#[derive(Debug, Clone, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct LiftedCall {
    file: String,
    /// Offset of the receiver: unique per call site, `x.m()` and `m(x)` alike.
    offset: usize,
    method: String,
    target: Type,
}

/// The lifted call sites of a compilation. Every context derived from the same
/// root shares one registry: loop bodies, lambdas and match branches drop their
/// context, and a site recorded there must still reach the transpiler.
#[derive(Debug, Clone, Default)]
pub struct LiftedCalls(Arc<Mutex<Vec<LiftedCall>>>);

impl LiftedCalls {
    fn entries(&self) -> MutexGuard<'_, Vec<LiftedCall>> {
        // A push cannot leave the vector half-written: poisoning is harmless.
        self.0.lock().unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    fn record(&self, call: LiftedCall) {
        let mut entries = self.entries();
        if !entries.contains(&call) {
            entries.push(call);
        }
    }

    /// Takes over the sites of a context built apart from this one (a module
    /// restored from the cache).
    pub fn absorb(&self, other: &LiftedCalls) {
        if Arc::ptr_eq(&self.0, &other.0) {
            return;
        }
        let incoming = other.entries().clone();
        for call in incoming {
            self.record(call);
        }
    }
}

impl PartialEq for LiftedCalls {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0) || *self.entries() == other.entries().clone()
    }
}

impl serde::Serialize for LiftedCalls {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.entries().serialize(serializer)
    }
}

impl<'de> serde::Deserialize<'de> for LiftedCalls {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let entries = Vec::<LiftedCall>::deserialize(deserializer)?;
        Ok(LiftedCalls(Arc::new(Mutex::new(entries))))
    }
}

/// When `callee(values...)` is a lifted method applied to a `State`: the
/// rewritten call. The site is recorded for [`recorded_call`].
pub fn resolve_lifted_call(context: &Context, callee: &Lang, values: &[Lang]) -> Option<Lang> {
    if context.state_lifts.is_empty() {
        return None;
    }
    let method = Var::try_from(callee.clone()).ok()?.get_name();
    if !context.state_lifts.iter().any(|(_, m)| *m == method) {
        return None;
    }
    let receiver = values.first()?;
    let receiver_type = typing(context, receiver).value;
    let inner = state_inner(&receiver_type)?;
    let (target, _) = context
        .state_lifts
        .iter()
        .find(|(target, m)| *m == method && same_type(context, target, inner))?;

    let h = receiver.get_help_data();
    let call = LiftedCall {
        file: h.get_file_name(),
        offset: h.get_offset(),
        method,
        target: target.clone(),
    };
    let rewritten = update_call(callee, values, target);
    context.lifted_calls.record(call);
    Some(rewritten)
}

/// The rewritten call for a site the checker recorded, `None` for every other call.
pub fn recorded_call(context: &Context, callee: &Lang, values: &[Lang]) -> Option<Lang> {
    let method = Var::try_from(callee.clone()).ok()?.get_name();
    let receiver = values.first()?;
    // The call inside the closure built by `update_call` shares the site's position.
    if matches!(receiver, Lang::Variable { name, .. } if name == INNER) {
        return None;
    }
    let h = receiver.get_help_data();
    let entries = context.lifted_calls.entries();
    let call = entries
        .iter()
        .find(|c| c.offset == h.get_offset() && c.method == method && c.file == h.get_file_name())?;
    Some(update_call(callee, values, &call.target))
}

/// `update(values[0], fn(typr_state_value: T): T { callee(typr_state_value, values[1..]) })`.
fn update_call(callee: &Lang, values: &[Lang], target: &Type) -> Lang {
    let h = values[0].get_help_data();
    let variable = |name: &str| Lang::Variable {
        name: name.to_string(),
        is_opaque: false,
        related_type: Type::Empty(h.clone()),
        help_data: h.clone(),
    };
    let mut arguments = vec![variable(INNER)];
    arguments.extend(values[1..].iter().cloned());
    let closure = Lang::Function {
        parameters: vec![ArgumentType::new(INNER, target)],
        return_type: target.clone(),
        body: Box::new(Lang::FunctionApp {
            identifier: Box::new(callee.clone()),
            arguments,
            help_data: h.clone(),
        }),
        help_data: h.clone(),
    };
    Lang::FunctionApp {
        identifier: Box::new(variable("update")),
        arguments: vec![values[0].clone(), closure],
        help_data: h,
    }
}

/// Whether `typ` is a `(self: T, ...) -> T` function without a variadic tail.
fn is_eligible(context: &Context, inner: &Type, typ: &Type) -> bool {
    let Type::Function(params, ret, _) = typ else {
        return false;
    };
    let Some((first, rest)) = params.split_first() else {
        return false;
    };
    first.get_argument_str() == "self"
        && same_type(context, inner, &first.get_type())
        && same_type(context, inner, ret)
        && !rest.iter().any(|p| p.is_variadic())
}

/// Whether a function `name` is already declared with a `State<inner>` first parameter.
fn defined_on_state(context: &Context, inner: &Type, name: &str) -> bool {
    context.get_functions_from_name(name).iter().any(|(_, typ)| {
        matches!(typ, Type::Function(params, _, _) if params
            .first()
            .and_then(|p| state_inner(&p.get_type()).map(|t| same_type(context, inner, t)))
            .unwrap_or(false))
    })
}

/// Types the directive: registers each lifted `(T, method)` pair in the context.
pub fn eval_state_lift(context: &Context, expr: &Lang) -> TypeContext {
    let Lang::StateLift {
        target,
        methods,
        help_data: h,
    } = expr
    else {
        unreachable!("eval_state_lift: called on a non-matching expression")
    };
    let done = |context: Context, errors: Vec<TypRError>| {
        TypeContext::new(Type::Empty(h.clone()), expr.clone(), context).with_errors(errors)
    };
    let invalid = |reason: String, h: &HelpData| TypRError::type_error(TypeError::InvalidStateLift(reason, h.clone()));

    let Some(inner) = state_inner(target) else {
        let reason = format!("expected a `State<T>` type, found {}", target.pretty());
        return done(context.clone(), vec![invalid(reason, h)]);
    };
    if !inner.extract_generics().is_empty() {
        let reason = format!("`State<{}>` is generic: name a concrete type", inner.pretty());
        return done(context.clone(), vec![invalid(reason, h)]);
    }
    let undefined = collect_undefined_aliases(context, inner);
    if !undefined.is_empty() {
        return done(context.clone(), undefined);
    }

    let mut errors = Vec::new();
    let mut names: Vec<String> = match methods {
        Some(listed) => listed.clone(),
        None => context
            .get_functions_from_type(inner)
            .into_iter()
            .filter(|(_, typ)| is_eligible(context, inner, typ))
            .map(|(var, _)| var.get_name())
            .collect(),
    };
    // `*` sees every overload entry; a listed name written twice stays twice and collides.
    if methods.is_none() {
        names.sort();
        names.dedup();
    }

    let mut acc = context.clone();
    for name in names {
        let collision = |reason: &str| {
            TypRError::type_error(TypeError::StateLiftCollision(
                name.clone(),
                reason.to_string(),
                h.clone(),
            ))
        };
        if STATE_NATIVES.contains(&name.as_str()) {
            errors.push(collision("it is part of the `State` API"));
            continue;
        }
        if methods.is_some() {
            let candidates = acc.get_functions_from_name(&name);
            if !candidates.iter().any(|(_, typ)| is_eligible(&acc, inner, typ)) {
                let reason = if candidates.is_empty() {
                    format!("no function named `{}`", name)
                } else {
                    format!("`{}` is not a `(self: {t}) -> {t}` method", name, t = inner.pretty())
                };
                errors.push(invalid(reason, h));
                continue;
            }
        }
        if acc
            .state_lifts
            .iter()
            .any(|(t, m)| *m == name && same_type(&acc, t, inner))
        {
            errors.push(collision("it is already lifted"));
            continue;
        }
        if defined_on_state(&acc, inner, &name) {
            errors.push(collision(
                "a function with this name is already defined on this `State`",
            ));
            continue;
        }
        acc = acc.push_state_lift(inner.clone(), name);
    }

    done(acc, errors)
}

/// The error for a function declared on a `State<T>` after `name` was lifted onto it.
pub fn redefinition_error(context: &Context, first_param: &Type, name: &str, h: &HelpData) -> Option<TypRError> {
    let inner = state_inner(first_param)?;
    context
        .state_lifts
        .iter()
        .any(|(t, m)| m == name && same_type(context, t, inner))
        .then(|| {
            TypRError::type_error(TypeError::StateLiftCollision(
                name.to_string(),
                "it is already lifted by an `embed State<...>` directive".to_string(),
                h.clone(),
            ))
        })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::processes::parsing::parse_from_string;
    use crate::processes::transpiling::translatable::RTranslatable;

    const BASE: &str = "
        type Personne <- list { nom: char, age: int };
        let older <- fn(self: Personne): Personne { self };
        let later <- fn(self: Personne, years: int): Personne { self };
        let name_of <- fn(self: Personne): char { self$nom };
    ";
    const JEAN: &str = "let jean <- Personne:{ nom: \"Jean\", age: 25 }.state();\n";

    /// Error codes and emitted R of `BASE`, then `rest`.
    fn check(rest: &str) -> (Vec<&'static str>, String) {
        let source = format!("{}{}", BASE, rest);
        let ast = parse_from_string(&source, "test.ty");
        let tc = typing(&Context::default(), &ast);
        let codes = tc.errors.iter().map(|e| e.code()).collect();
        let r = tc.lang.to_r(&tc.context).0;
        (codes, r)
    }

    fn codes(rest: &str) -> Vec<&'static str> {
        check(rest).0
    }

    #[test]
    fn star_lifts_eligible_methods_and_returns_empty() {
        let src = format!(
            "embed State<Personne>::*;\n{JEAN}let a: Empty <- jean.older();\njean.later(years = 5);\nlater(jean, 2);\n\
             let p: Personne <- jean.get().older();\n"
        );
        assert_eq!(codes(&src), Vec::<&str>::new());
    }

    #[test]
    fn lifted_calls_become_updates_in_every_scope() {
        let src = "embed State<Personne>::*;
            let go <- fn(n: int): int {
                let c <- Personne:{ nom: \"x\", age: n }.state();
                for (i in [1, 2]) { c.older(); };
                let f <- fn(x: int): int { c.later(x); x };
                if (true) { c.older(); };
                f(1)
            };";
        let ast = parse_from_string(&format!("{BASE}{src}"), "test.ty");
        let tc = typing(&Context::default(), &ast);
        assert!(tc.errors.is_empty(), "{:?}", tc.errors);
        assert_eq!(tc.context.lifted_calls.entries().len(), 3);
    }

    #[test]
    fn without_the_directive_the_call_is_rejected() {
        assert_eq!(codes(&format!("{JEAN}jean.older();\n")), vec!["T042"]);
    }

    #[test]
    fn selection_lifts_only_the_listed_methods() {
        let src = format!("embed State<Personne>::{{older}};\n{JEAN}jean.older();\njean.later(1);\n");
        assert_eq!(codes(&src), vec!["T042"]);
    }

    #[test]
    fn non_eligible_or_unknown_names_are_errors() {
        assert_eq!(codes("embed State<Personne>::{name_of};\n"), vec!["T073"]);
        assert_eq!(codes("embed State<Personne>::{nothing};\n"), vec!["T073"]);
        assert_eq!(codes("embed Factor<Personne>::*;\n"), vec!["T073"]);
    }

    #[test]
    fn collisions_are_errors() {
        assert_eq!(
            codes("let set <- fn(self: Personne): Personne { self };\nembed State<Personne>::{set};\n"),
            vec!["T074"]
        );
        assert_eq!(
            codes("embed State<Personne>::{older};\nembed State<Personne>::{older};\n"),
            vec!["T074"]
        );
        assert_eq!(
            codes("let older <- fn(self: State<Personne>): Empty { print(1) };\nembed State<Personne>::{older};\n"),
            vec!["T074"]
        );
        assert_eq!(
            codes("embed State<Personne>::{older};\nlet older <- fn(self: State<Personne>): Empty { print(1) };\n"),
            vec!["T074"]
        );
    }

    #[test]
    fn the_state_api_stays_available() {
        let src = format!(
            "embed State<Personne>::*;\n{JEAN}jean.older();\nlet p <- jean.get();\njean.set(p);\n\
             jean.update(older);\nlet v: int <- jean.version();\n"
        );
        assert_eq!(codes(&src), Vec::<&str>::new());
    }

    #[test]
    fn two_states_may_lift_the_same_name() {
        let src = format!(
            "type Animal <- list {{ nom: char, age: int }};\n\
             let older <- fn(self: Animal): Animal {{ self }};\n\
             embed State<Personne>::{{older}};\nembed State<Animal>::{{older}};\n\
             {JEAN}let rex <- Animal:{{ nom: \"Rex\", age: 3 }}.state();\njean.older();\nrex.older();\n"
        );
        assert_eq!(codes(&src), Vec::<&str>::new());
    }

    #[test]
    fn emitted_r_is_a_plain_update() {
        let (errors, r) = check(&format!("embed State<Personne>::*;\n{JEAN}jean.older();\n"));
        assert!(errors.is_empty(), "{errors:?}");
        assert!(r.contains("update(") && r.contains("older(typr_state_value)"), "{r}");
    }
}
