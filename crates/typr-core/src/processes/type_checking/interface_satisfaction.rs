//! Structural interface satisfaction — the core check behind interface
//! constructors (`interface_constructeurs.md`): "does this concrete type
//! provide every method an interface requires, with a compatible signature?"
//!
//! This is deliberately independent from `Type::is_subtype_raw`'s
//! `(_, Interface)` arm, which only accepts an exact `ArgumentType` match
//! (name + type equality) between the candidate's natural interface
//! (`Type::to_interface`) and the required one. The RFC (§8.1) asks for
//! variance-aware compatibility instead: a candidate method may accept a
//! *broader* parameter type than required (contravariance) and return a
//! *narrower* type than required (covariance) and still satisfy the
//! interface. Both `check_interface_satisfaction` (used at alias-declaration
//! time for `Record & Interface` intersections, `type_checking/mod.rs`'s
//! `Lang::Alias` arm) and the `I(x)` interface-constructor call form
//! (`function_application.rs`) share this single primitive.
use crate::components::context::Context;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::intersection_type::IntersectionType;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::{is_rigid_name, takes_self_twice, Type};
use crate::processes::type_checking::facets;
use crate::processes::type_checking::signature_normalization::{rewrite, visit};
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::utils::builder;
use std::collections::{HashMap, HashSet};

/// Why `concrete` fails to satisfy an interface's required methods.
#[derive(Debug, Clone)]
pub enum InterfaceSatisfactionError {
    /// Required method names with no same-named counterpart at all.
    Missing(Vec<String>),
    /// A same-named method exists but its signature isn't compatible —
    /// `(method_name, required_signature, found_signature)`.
    Incompatible(String, Box<Type>, Box<Type>),
}

/// Suffix of a method generic in an instantiated interface: `U'`. It cannot be
/// written in a source file, so every other generic (but `Self`) of a method is
/// an argument of the interface that is still to be inferred.
const METHOD_GENERIC: char = '\'';

/// Instantiates the methods of the interface body `typ` declared as
/// `type I<params> <- interface { ... }` with the arguments `args`. The other
/// generics belong to their method and are marked, so that an argument named
/// like one of them cannot capture it.
pub(crate) fn instantiate_interface(typ: &Type, params: &[Type], args: &[Type]) -> Type {
    rewrite(typ, &mut |t| match t {
        Type::Interface(methods, h) => Some(Type::Interface(
            methods
                .iter()
                .map(|method| {
                    let signature = rewrite(&method.get_type(), &mut |g| match g {
                        Type::Generic(name, gh) if name != "Self" && !is_rigid_name(name) => Some(
                            params
                                .iter()
                                .position(|p| matches!(p, Type::Generic(n, _) if n == name))
                                .and_then(|i| args.get(i).cloned())
                                .unwrap_or_else(|| {
                                    let mut marked = name.clone();
                                    if !marked.ends_with(METHOD_GENERIC) {
                                        marked.push(METHOD_GENERIC);
                                    }
                                    Type::Generic(marked, gh.clone())
                                }),
                        ),
                        _ => None,
                    });
                    method.clone().set_type(signature)
                })
                .collect(),
            h.clone(),
        )),
        _ => None,
    })
}

/// `typ` as the source writes it: a method generic without its mark.
fn unmarked(typ: &Type) -> Type {
    rewrite(typ, &mut |t| match t {
        Type::Generic(name, h) if name.ends_with(METHOD_GENERIC) => Some(Type::Generic(
            name.trim_end_matches(METHOD_GENERIC).to_string(),
            h.clone(),
        )),
        _ => None,
    })
}

fn is_argument_generic(name: &str) -> bool {
    name != "Self" && !is_rigid_name(name) && !name.ends_with(METHOD_GENERIC)
}

/// Whether `typ` mentions a generic other than `Self` and the rigids.
pub(crate) fn has_open_generic(typ: &Type) -> bool {
    let mut found = false;
    visit(typ, &mut |t| {
        found |= matches!(t, Type::Generic(name, _) if name != "Self" && !is_rigid_name(name))
    });
    found
}

type Bindings = HashMap<String, Type>;

fn substitute(typ: &Type, binds: &Bindings) -> Type {
    rewrite(typ, &mut |t| match t {
        Type::Generic(name, _) => binds.get(name).cloned(),
        _ => None,
    })
}

/// Walks `found` (a signature of the candidate) and `required` (the one of the
/// interface) side by side. A generic of `found` takes the required type, an
/// argument of the interface takes the found type. The first binding wins:
/// `signatures_compatible` then refuses what disagrees with it.
fn bind(context: &Context, found: &Type, required: &Type, own: &mut Bindings, args: &mut Bindings) {
    match (found, required) {
        (Type::Generic(name, _), _) if name != "Self" && !is_rigid_name(name) => {
            if !matches!(required, Type::Generic(r, _) if is_argument_generic(r)) {
                own.entry(name.clone()).or_insert_with(|| required.clone());
            }
        }
        (_, Type::Generic(name, _)) if is_argument_generic(name) => {
            args.entry(name.clone()).or_insert_with(|| found.clone().generalize());
        }
        (Type::Function(fp, fr, _), Type::Function(rp, rr, _)) if fp.len() == rp.len() => {
            // Return first: it is the covariant, hence narrowest, position.
            bind(context, fr, rr, own, args);
            for (f, r) in fp.iter().zip(rp) {
                bind(context, &f.get_type(), &r.get_type(), own, args);
            }
        }
        (Type::Vec(_, _, fe, _), Type::Vec(_, _, re, _)) => bind(context, fe, re, own, args),
        (Type::Alias(fname, fa, _, _), Type::Alias(rname, ra, _, _)) if fname == rname && fa.len() == ra.len() => {
            fa.iter().zip(ra).for_each(|(f, r)| bind(context, f, r, own, args));
        }
        (Type::Tuple(fs, _), Type::Tuple(rs, _)) if fs.len() == rs.len() => {
            fs.iter().zip(rs).for_each(|(f, r)| bind(context, f, r, own, args));
        }
        (Type::Record(fs, _), Type::Record(rs, _)) => {
            for r in rs {
                if let Some(f) = fs.iter().find(|f| f.get_argument_str() == r.get_argument_str()) {
                    bind(context, &f.get_type(), &r.get_type(), own, args);
                }
            }
        }
        (Type::Tag(fname, f, _), Type::Tag(rname, r, _)) if fname == rname => bind(context, f, r, own, args),
        // `Option<T>` against the union it stands for.
        (Type::Alias(..), _) | (_, Type::Alias(..)) => {
            let (f, r) = (reduce_type(context, found), reduce_type(context, required));
            if !matches!(f, Type::Alias(..)) && !matches!(r, Type::Alias(..)) {
                bind(context, &f, &r, own, args);
            }
        }
        (Type::Operator(TypeOperator::Union, ..), Type::Operator(TypeOperator::Union, ..)) => {
            for f in union_members(found) {
                if let Type::Tag(tag, ..) = &f {
                    if let Some(r) = union_members(required)
                        .iter()
                        .find(|r| matches!(r, Type::Tag(other, ..) if other == tag))
                    {
                        bind(context, &f, r, own, args);
                    }
                }
            }
        }
        _ => {}
    }
}

fn union_members(typ: &Type) -> Vec<Type> {
    match typ {
        Type::Operator(TypeOperator::Union, a, b, _) => {
            let mut members = union_members(a);
            members.extend(union_members(b));
            members
        }
        other => vec![other.clone()],
    }
}

/// A record or a data frame: the types whose values carry, in their R class,
/// what a function declared on a wider one dispatches on.
fn is_record_like(context: &Context, typ: &Type) -> bool {
    matches!(
        reduce_type(context, typ),
        Type::Record(..) | Type::Vec(VecType::DataFrame, ..)
    )
}

/// The method `concrete` takes under `name` from a wider record or data frame,
/// when it has none of its own (rfcs/0000-methods-on-wider-types.md). Only the
/// parameters become `Self`: a function of the wider type returns the wider
/// type. The narrowest receiver wins; two unrelated ones give no method.
pub(crate) fn wider_method(context: &Context, concrete: &Type, name: &str) -> Option<Type> {
    if !is_record_like(context, concrete) {
        return None;
    }
    let candidates: Vec<(Type, Type)> = context
        .get_functions_from_name(name)
        .into_iter()
        .filter_map(|(_, function)| {
            let receiver = function.get_first_parameter()?;
            (is_record_like(context, &receiver) && concrete.is_subtype(&receiver, context).0)
                .then_some((receiver, function))
        })
        .collect();
    let narrower = |a: &Type, b: &Type| a.is_subtype(b, context).0 && !b.is_subtype(a, context).0;
    let mut narrowest = candidates
        .iter()
        .filter(|(receiver, _)| !candidates.iter().any(|(other, _)| narrower(other, receiver)));
    let (receiver, function) = narrowest.next()?;
    if narrowest.any(|(_, other)| other != function) {
        return None;
    }
    let Type::Function(params, ret, h) = function else {
        return None;
    };
    let params = params
        .iter()
        .map(|p| {
            if &p.get_type() == receiver {
                p.clone().set_type(builder::self_generic_type())
            } else {
                p.clone()
            }
        })
        .collect();
    Some(Type::Function(params, ret.clone(), h.clone()))
}

/// Adds to `methods` the required ones that `concrete` takes from a wider type.
pub(crate) fn add_wider_methods(
    context: &Context,
    concrete: &Type,
    required: &HashSet<ArgumentType>,
    methods: &mut HashSet<ArgumentType>,
) {
    for method in required {
        let name = method.get_argument_str();
        if methods.iter().any(|m| m.get_argument_str() == name) {
            continue;
        }
        if let Some(found) = wider_method(context, concrete, &name) {
            methods.insert(ArgumentType::new(&name, &found.normalize_fn_param_names()));
        }
    }
}

/// The methods `concrete` provides under `name`, with `Self` in their receiver.
fn methods_named(context: &Context, concrete: &Type, name: &str) -> Vec<Type> {
    let from_set = |methods: &HashSet<ArgumentType>| -> Vec<Type> {
        methods
            .iter()
            .filter(|m| m.get_argument_str() == name)
            .map(|m| m.get_type())
            .collect()
    };
    match concrete {
        Type::Interface(methods, _) => return from_set(methods),
        Type::Generic(rigid, _) => {
            return context
                .get_interface_constraint(rigid)
                .and_then(|bound| facets::interface_facet(context, bound))
                .map(|methods| from_set(&methods))
                .unwrap_or_default()
        }
        _ => {}
    }
    let mut functions: Vec<Type> = context
        .get_functions_from_type(concrete)
        .into_iter()
        .filter(|(var, _)| var.get_name() == name)
        .map(|(_, typ)| typ)
        .collect();
    // `get: (Box<T>) -> T` answers for every `Box<...>`.
    if let Type::Alias(alias, ..) = concrete {
        functions.extend(
            context
                .get_functions_from_name(name)
                .into_iter()
                .map(|(_, typ)| typ)
                .filter(|typ| {
                    matches!(typ.get_first_parameter(), Some(Type::Alias(n, args, ..))
                        if &n == alias && args.iter().any(has_open_generic))
                }),
        );
    }
    if functions.is_empty() {
        return wider_method(context, concrete, name).into_iter().collect();
    }
    functions
        .into_iter()
        .filter_map(|function| {
            let receiver = function.get_first_parameter()?;
            let mut own = Bindings::new();
            bind(context, &receiver, concrete, &mut own, &mut Bindings::new());
            let function = substitute(&function, &own);
            let receiver = substitute(&receiver, &own);
            Some(function.replace_function_types(receiver, builder::self_generic_type()))
        })
        .collect()
}

/// `found` against `required`: the generics of the required method are opaque
/// (the implementation must work for every one of them), those of `found` are
/// instantiated, and `args` receives the arguments of the interface.
fn method_matches(context: &Context, required: &Type, found: &Type, args: &mut Bindings) -> bool {
    let mut opaque = Bindings::new();
    visit(required, &mut |t| {
        if let Type::Generic(name, h) = t {
            if name.ends_with(METHOD_GENERIC) {
                opaque.insert(name.clone(), Type::Generic(format!("__rigid_{}", name), h.clone()));
            }
        }
    });
    let required = substitute(required, &opaque);
    let mut own = Bindings::new();
    let mut inferred = args.clone();
    bind(context, found, &required, &mut own, &mut inferred);
    // An argument nothing determines is left open.
    let mut open = inferred.clone();
    visit(&required, &mut |t| {
        if let Type::Generic(name, h) = t {
            if is_argument_generic(name) {
                open.entry(name.clone()).or_insert_with(|| Type::Any(h.clone()));
            }
        }
    });
    let required = substitute(&required, &open);
    let found = substitute(found, &own);
    let compatible = signatures_compatible(context, &reduce_type(context, &required), &reduce_type(context, &found));
    if compatible {
        *args = inferred;
    }
    compatible
}

/// Checks `concrete` against interface methods that carry generics, and returns
/// what it binds the arguments of the interface to.
pub(crate) fn match_interface(
    context: &Context,
    concrete: &Type,
    required_methods: &HashSet<ArgumentType>,
) -> Result<HashMap<String, Type>, InterfaceSatisfactionError> {
    if let Type::Operator(TypeOperator::Union, left, right, _) = concrete {
        if let Some(method) = required_methods.iter().find(|m| takes_self_twice(m)) {
            return Err(InterfaceSatisfactionError::Incompatible(
                method.get_argument_str(),
                Box::new(method.get_type()),
                Box::new(concrete.clone()),
            ));
        }
        let first = match_interface(context, left, required_methods)?;
        let second = match_interface(context, right, required_methods)?;
        if let Some(method) = required_methods.iter().find(|_| first != second) {
            return Err(InterfaceSatisfactionError::Incompatible(
                method.get_argument_str(),
                Box::new(method.get_type()),
                Box::new(concrete.clone()),
            ));
        }
        return Ok(first);
    }
    let mut required: Vec<&ArgumentType> = required_methods.iter().collect();
    required.sort_by_key(|m| m.get_argument_str());
    let mut args = Bindings::new();
    let mut missing = Vec::new();
    let mut incompatible = None;
    for method in required {
        let name = method.get_argument_str();
        let found = methods_named(context, concrete, &name);
        if found.is_empty() {
            missing.push(name);
        } else if !found
            .iter()
            .any(|f| method_matches(context, &method.get_type(), f, &mut args))
            && incompatible.is_none()
        {
            incompatible = Some(InterfaceSatisfactionError::Incompatible(
                name,
                Box::new(method.get_type()),
                Box::new(found[0].clone()),
            ));
        }
    }
    if !missing.is_empty() {
        return Err(InterfaceSatisfactionError::Missing(missing));
    }
    match incompatible {
        Some(error) => Err(error),
        None => Ok(args),
    }
}

/// Why `concrete` is not the interface `bound` (`Boxy<char>`, as written):
/// the text of the error and a way out of it.
pub(crate) fn explain_mismatch(context: &Context, concrete: &Type, bound: &Type) -> Option<(String, String)> {
    let Type::Alias(interface, args, ..) = bound else {
        return None;
    };
    // A rigid name is internal: the general message does not show it.
    if matches!(concrete, Type::Generic(name, _) if is_rigid_name(name)) {
        return None;
    }
    let methods = facets::interface_facet(context, &reduce_type(context, bound))?;
    let error = check_interface_satisfaction(context, concrete, &methods).err()?;
    let head = format!("`{}` is not a `{}`", concrete.pretty(), bound.pretty());
    let (name, required, found) = match error {
        InterfaceSatisfactionError::Missing(names) => {
            return Some((
                format!("{head}: it has no `{}`", names.join("`, `")),
                format!("Define `{}` for `{}`.", names.join("`, `"), concrete.pretty()),
            ))
        }
        InterfaceSatisfactionError::Incompatible(name, required, found) => (name, required, found),
    };
    let found = match concrete {
        Type::Alias(..) => found.replace_function_types(builder::self_generic_type(), concrete.clone()),
        _ => *found,
    };
    let mut method_generics = Vec::new();
    visit(&required, &mut |t| {
        if let Type::Generic(generic, _) = t {
            let written = generic.trim_end_matches(METHOD_GENERIC).to_string();
            if generic.ends_with(METHOD_GENERIC) && !method_generics.contains(&written) {
                method_generics.push(written);
            }
        }
    });
    let reason = match (&found, &*required) {
        (Type::Function(_, got, _), Type::Function(_, wanted, _))
            if method_generics.is_empty() && !has_open_generic(wanted) && !got.is_subtype(wanted, context).0 =>
        {
            format!(
                "`{name}` returns {}, but `{}` requires {}",
                got.pretty(),
                bound.pretty(),
                wanted.pretty()
            )
        }
        _ => format!(
            "`{name}` is {}, but `{}` requires {}{}",
            found.pretty(),
            bound.pretty(),
            unmarked(&required).pretty(),
            method_generics
                .iter()
                .map(|g| format!(" for every `{g}`"))
                .collect::<String>()
        ),
    };
    // The arguments it does satisfy, read from the interface left open.
    let help = context
        .get_matching_alias_signature(&crate::components::language::var::Var::from_name(interface))
        .filter(|(_, params)| !args.is_empty() && params.len() == args.len())
        .and_then(|(body, params)| {
            let open = instantiate_interface(&body, &params, &params);
            let inferred = match_interface(context, concrete, &facets::interface_facet(context, &open)?).ok()?;
            let arguments = params
                .iter()
                .map(|p| match p {
                    Type::Generic(n, _) => inferred.get(n).map(|t| t.pretty()),
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()?;
            Some(format!(
                "`{}` satisfies `{interface}<{}>`.",
                concrete.pretty(),
                arguments.join(", ")
            ))
        })
        .unwrap_or_else(|| match method_generics.first() {
            Some(g) => format!(
                "Keep `{g}` generic in `{name}`; if it depends on the type, list it: `{interface}<.., {g}>`."
            ),
            None => format!("Change `{name}` for `{}`.", concrete.pretty()),
        });
    Some((format!("{head}. {reason}"), help))
}

/// Whether checking `concrete` against `required_methods` needs
/// `match_interface`: a generic to bind, or a generic type as candidate.
pub(crate) fn needs_matching(concrete: &Type, required_methods: &HashSet<ArgumentType>) -> bool {
    required_methods.iter().any(|m| has_open_generic(&m.get_type()))
        // A rigid has the methods of its bound, not free functions.
        || matches!(concrete, Type::Generic(name, _) if is_rigid_name(name))
        || matches!(concrete, Type::Alias(_, args, ..) if !args.is_empty())
}

/// Gathers the union of "natural interface" methods (`Type::to_interface`)
/// that `concrete` provides. For a plain type this is just its own natural
/// interface. For an intersection (`Movable & Point`), `to_interface` must be
/// called on each *raw*, un-reduced member that is itself record-shaped
/// (`Point`, not the merged/anonymous record `facets::record_facet` would
/// build) — free functions are looked up by `Context::get_functions_from_type`
/// via an exact match against the *nominal* type a `let` parameter was
/// declared with (e.g. `Type::Alias("Point", ...)`), so collapsing several
/// record members into one synthetic `Type::Record` would silently break
/// that lookup for every named-alias member.
fn candidate_methods(context: &Context, concrete: &Type) -> HashSet<ArgumentType> {
    match concrete {
        Type::Operator(TypeOperator::Intersection, ..) => match IntersectionType::try_from(concrete.clone()) {
            Ok(flat) => flat
                .get_types()
                .iter()
                .filter(|member| matches!(reduce_type(context, member), Type::Record(_, _)))
                .flat_map(|member| match member.to_interface(context) {
                    Type::Interface(methods, _) => methods,
                    _ => HashSet::new(),
                })
                .collect(),
            Err(_) => HashSet::new(),
        },
        _ => match concrete.to_interface(context) {
            Type::Interface(methods, _) => methods,
            _ => HashSet::new(),
        },
    }
}

/// Checks that `concrete` structurally implements every method in
/// `required_methods` (typically an interface's method set, e.g. from
/// `facets::interface_facet`). `concrete` should be the type as originally
/// written (e.g. the full `Movable & Point` intersection, or a plain
/// `Type::Alias`/`Type::Record`) rather than a facet-merged reconstruction —
/// see `candidate_methods` above. Returns `Ok(())` when satisfied.
pub fn check_interface_satisfaction(
    context: &Context,
    concrete: &Type,
    required_methods: &HashSet<ArgumentType>,
) -> Result<(), InterfaceSatisfactionError> {
    // A union implements what all its members implement (see `is_subtype_raw`).
    if let Type::Operator(TypeOperator::Union, left, right, _) = concrete {
        if let Some(method) = required_methods.iter().find(|m| takes_self_twice(m)) {
            return Err(InterfaceSatisfactionError::Incompatible(
                method.get_argument_str(),
                Box::new(method.get_type()),
                Box::new(concrete.clone()),
            ));
        }
        check_interface_satisfaction(context, left, required_methods)?;
        return check_interface_satisfaction(context, right, required_methods);
    }
    if needs_matching(concrete, required_methods) {
        return match_interface(context, concrete, required_methods).map(|_| ());
    }
    let mut candidate_methods = candidate_methods(context, concrete);
    add_wider_methods(context, concrete, required_methods, &mut candidate_methods);

    let mut missing = Vec::new();
    for required in required_methods {
        let name = required.get_argument_str();
        match candidate_methods.iter().find(|m| m.get_argument_str() == name) {
            None => missing.push(name),
            Some(found) => {
                if missing.is_empty() && !signatures_compatible(context, &required.get_type(), &found.get_type()) {
                    return Err(InterfaceSatisfactionError::Incompatible(
                        name,
                        Box::new(required.get_type()),
                        Box::new(found.get_type()),
                    ));
                }
            }
        }
    }

    if !missing.is_empty() {
        missing.sort();
        return Err(InterfaceSatisfactionError::Missing(missing));
    }
    Ok(())
}

/// `found` (the candidate's method) is compatible with `required` (the
/// interface's declared method) when parameters are contravariant (each
/// required parameter must be a subtype of the candidate's corresponding
/// parameter — the candidate is allowed to accept a broader type) and the
/// return type is covariant (the candidate's return must be a subtype of the
/// required return type).
pub(crate) fn signatures_compatible(context: &Context, required: &Type, found: &Type) -> bool {
    match (required, found) {
        (Type::Function(req_args, req_ret, _), Type::Function(found_args, found_ret, _)) => {
            req_args.len() == found_args.len()
                && req_args
                    .iter()
                    .zip(found_args.iter())
                    .all(|(rp, fp)| rp.get_type().is_subtype(&fp.get_type(), context).0)
                && returns_compatible(context, req_ret, found_ret)
        }
        _ => required == found,
    }
}

/// `Self` is a generic, and any type is a subtype of a generic: a required
/// `-> Self` is only answered by `Self` itself (the candidate's own type, once
/// substituted), by a type still open or by `Any` (cases/0252). The test is on
/// the name: two flexible generics compare equal.
fn returns_compatible(context: &Context, required: &Type, found: &Type) -> bool {
    match required {
        Type::Generic(name, _) if name == "Self" => matches!(found, Type::Generic(_, _) | Type::Any(_)),
        _ => found.is_subtype(required, context).0,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn movable_methods() -> HashSet<ArgumentType> {
        let mut set = HashSet::new();
        set.insert(ArgumentType::new(
            "move",
            &builder::function_type(
                &[
                    builder::self_generic_type(),
                    builder::number_type(),
                    builder::number_type(),
                ],
                builder::self_generic_type(),
            ),
        ));
        set
    }

    #[test]
    fn test_missing_method() {
        let context = Context::default();
        let concrete = builder::record_type(&[("x".to_string(), builder::integer_type_default())]);
        let err = check_interface_satisfaction(&context, &concrete, &movable_methods())
            .expect_err("should be missing `move`");
        match err {
            InterfaceSatisfactionError::Missing(names) => {
                assert_eq!(names, vec!["move".to_string()])
            }
            _ => panic!("expected Missing"),
        }
    }

    #[test]
    fn test_satisfied_via_free_function() {
        let base = Context::default().push_alias("Point".to_string(), builder::record_type(&[]));
        let move_fn_type = builder::function_type(
            &[
                Type::Alias("Point".to_string(), vec![], false, Default::default()),
                builder::number_type(),
                builder::number_type(),
            ],
            Type::Alias("Point".to_string(), vec![], false, Default::default()),
        );
        let concrete = Type::Alias("Point".to_string(), vec![], false, Default::default());
        let move_var = crate::components::language::var::Var::from_name("move").set_type(concrete.clone());
        let context = base.clone().push_var_type(move_var, move_fn_type, &base);
        assert!(check_interface_satisfaction(&context, &concrete, &movable_methods()).is_ok());
    }

    #[test]
    fn test_contravariant_param_and_covariant_return_ok() {
        // Interface requires (Self, number, number) -> Self. A candidate that
        // accepts a broader `Any` param and returns a narrower alias whose
        // supertype is Self should still be considered compatible for the
        // plain-equality parts (Self <-> Self here), while genuinely broader
        // param types must be accepted.
        let context = Context::default();
        let required = builder::function_type(
            &[builder::integer_type_default(), builder::integer_type_default()],
            builder::integer_type_default(),
        );
        let found = builder::function_type(
            &[builder::any_type(), builder::any_type()],
            builder::integer_type_default(),
        );
        assert!(signatures_compatible(&context, &required, &found));
    }

    #[test]
    fn test_incompatible_param_type() {
        let context = Context::default();
        let required = builder::function_type(&[builder::any_type()], builder::integer_type_default());
        let found = builder::function_type(&[builder::integer_type_default()], builder::integer_type_default());
        // `found` only accepts int, but the interface promises callers can
        // pass Any — found is narrower than required, so incompatible.
        assert!(!signatures_compatible(&context, &required, &found));
    }
}
