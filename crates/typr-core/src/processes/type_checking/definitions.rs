//! The registry of the user's function definitions
//! (rfcs/0000-bare-values-and-static-calls.md, typing rules 1 and 4).
//!
//! Two definitions of one name with the same parameter types, aliases expanded,
//! are an error (T091). Two definitions R would give one name to are emitted
//! under longer names, and the calls name the chosen definition directly.

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::refinement::Length;
use crate::components::r#type::Type;
use crate::processes::type_checking::signature_normalization::rewrite;
use crate::processes::type_checking::type_comparison::reduce_type;
use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Definition {
    pub name: String,
    /// The parameter types as written.
    pub params: Vec<Type>,
    /// The same, aliases expanded: what makes two definitions the same one.
    canonical: Vec<Type>,
    variadic: bool,
    pub exported: bool,
    /// Position of the defined name, which identifies the definition.
    pub site: HelpData,
    scope: usize,
}

/// A parameter type with transparent aliases expanded, `[1, T]` read as `T`
/// (R has one value for both) and generics numbered by order of appearance.
fn canonical(context: &Context, typ: &Type, generics: &mut Vec<String>) -> Type {
    rewrite(&reduce_type(context, typ), &mut |t| match t {
        Type::Vec(_, length, element, _) if *length == Length::known(1) => {
            element.is_primitive().then(|| (**element).clone())
        }
        Type::Generic(name, h) => {
            let index = generics.iter().position(|g| g == name).unwrap_or_else(|| {
                generics.push(name.clone());
                generics.len() - 1
            });
            Some(Type::Generic(format!("G{index}"), h.clone()))
        }
        _ => None,
    })
}

fn same_signature(a: &Definition, b: &Definition) -> bool {
    a.variadic == b.variadic && a.canonical == b.canonical
}

/// The R classes of a definition's parameters: all that R can dispatch on.
fn classes(context: &Context, definition: &Definition) -> Vec<String> {
    definition
        .params
        .iter()
        .map(|t| match context.get_class_unquoted(t) {
            class if class == "Any" => "default".to_string(),
            class => class,
        })
        .collect()
}

/// The definitions of `name` in one scope that share an R name with another one.
fn colliding<'a>(context: &'a Context, name: &str, scope: usize) -> Vec<&'a Definition> {
    let all: Vec<&Definition> = context
        .definitions
        .iter()
        .filter(|d| d.name == name && d.scope == scope)
        .collect();
    if all.len() < 2 {
        return Vec::new();
    }
    let first: Vec<Option<String>> = all.iter().map(|d| classes(context, d).first().cloned()).collect();
    all.iter()
        .enumerate()
        .filter(|(i, _)| first.iter().enumerate().any(|(j, c)| *i != j && *c == first[*i]))
        .map(|(_, d)| *d)
        .collect()
}

/// Whether a definition of `name` is emitted as the method `name.class`.
pub fn has_method(context: &Context, name: &str, class: &str) -> bool {
    context
        .definitions
        .iter()
        .any(|d| d.name == name && classes(context, d).first().is_some_and(|c| c == class))
}

/// Whether calls to `name` must name the definition they chose.
pub fn has_collision(context: &Context, name: &str) -> bool {
    context
        .definitions
        .iter()
        .any(|d| d.name == name && !colliding(context, name, d.scope).is_empty())
}

/// The R name of `definition` when `name.Suffix` is taken by another one:
/// as many parameter classes as it takes to tell them apart, then a number.
fn unique_name(context: &Context, definition: &Definition) -> Option<String> {
    let group = colliding(context, &definition.name, definition.scope);
    if !group.iter().any(|d| d.site == definition.site) {
        return None;
    }
    let own = classes(context, definition);
    let others: Vec<Vec<String>> = group
        .iter()
        .filter(|d| d.site != definition.site)
        .map(|d| classes(context, d))
        .collect();
    let prefix = |c: &[String], k: usize| c[..k.min(c.len())].to_vec();
    let distinct = (1..=own.len()).find(|k| others.iter().all(|o| prefix(o, *k) != prefix(&own, *k)));
    let mut parts = vec![definition.name.clone()];
    match distinct {
        Some(k) => parts.extend(prefix(&own, k)),
        None => {
            let rank = group
                .iter()
                .filter(|d| classes(context, d) == own)
                .position(|d| d.site == definition.site)
                .unwrap_or(0);
            parts.extend(own);
            parts.push((rank + 1).to_string());
        }
    }
    Some(parts.join("."))
}

/// The unique R name of the definition whose name is written at `site`, if it
/// needs one.
pub fn unique_name_at(context: &Context, name: &str, site: &HelpData) -> Option<String> {
    let definition = context.definitions.iter().find(|d| d.name == name && d.site == *site)?;
    unique_name(context, definition)
}

/// The unique R name of the definition of `name` with these parameter types.
pub fn unique_name_for(context: &Context, name: &str, params: &[Type]) -> Option<String> {
    let mut generics = Vec::new();
    let wanted: Vec<Type> = params.iter().map(|t| canonical(context, t, &mut generics)).collect();
    let definition = context
        .definitions
        .iter()
        .filter(|d| d.name == name && d.canonical == wanted)
        .max_by_key(|d| d.scope)?;
    unique_name(context, definition)
}

/// Record the definition of `name`, and report what makes it clash with an
/// earlier one of the same scope.
pub fn register_definition(
    context: Context,
    name: &str,
    parameters: &[ArgumentType],
    exported: bool,
    site: HelpData,
) -> (Context, Option<TypRError>) {
    let params: Vec<Type> = parameters.iter().map(|p| p.get_type()).collect();
    let mut generics = Vec::new();
    let definition = Definition {
        name: name.to_string(),
        canonical: params.iter().map(|t| canonical(&context, t, &mut generics)).collect(),
        variadic: parameters.last().is_some_and(|p| p.is_variadic()),
        params,
        exported,
        site,
        scope: context.scope_depth,
    };
    let twin = context
        .definitions
        .iter()
        .position(|d| d.name == name && d.scope == definition.scope && same_signature(d, &definition));
    let mut error = twin.and_then(|i| {
        let other = &context.definitions[i];
        // The same statement typed again is not a second definition.
        (other.site != definition.site).then(|| {
            TypRError::type_error(TypeError::DuplicateDefinition(
                name.to_string(),
                definition.params.clone(),
                other.params.clone(),
                definition.site.clone(),
            ))
        })
    });
    let mut context = context;
    match twin {
        Some(i) => context.definitions[i] = definition.clone(),
        None => context.definitions.push(definition.clone()),
    }
    if error.is_none() {
        let own = classes(&context, &definition);
        error = context
            .definitions
            .iter()
            .find(|d| {
                d.name == name
                    && d.scope == definition.scope
                    && !same_signature(d, &definition)
                    && (d.exported || definition.exported)
                    && classes(&context, d) == own
            })
            .map(|other| {
                TypRError::type_error(TypeError::IndistinguishableExport(
                    name.to_string(),
                    other.params.clone(),
                    definition.params.clone(),
                    definition.site.clone(),
                ))
            });
    }
    (context, error)
}

#[cfg(test)]
mod tests {
    use crate::components::context::Context;
    use crate::processes::parsing::parse_from_string;
    use crate::processes::type_checking::type_checker::TypeChecker;
    use crate::processes::type_checking::typing_with_errors;

    fn codes(source: &str) -> Vec<&'static str> {
        let ast = parse_from_string(source, "test.ty");
        typing_with_errors(&Context::default(), &ast)
            .errors
            .iter()
            .filter_map(|e| match e {
                crate::components::error_message::typr_error::TypRError::Type(e) => Some(e.code()),
                _ => None,
            })
            .collect()
    }

    fn r_code(source: &str) -> String {
        let ast = parse_from_string(source, "test.ty");
        TypeChecker::new(Context::default()).typing(&ast).transpile()
    }

    #[test]
    fn test_two_aliases_of_one_type_give_one_signature() {
        let source = "type Meters <- num; type Seconds <- num;\n\
                      let unit_of <- fn(a: Meters): char { \"m\" };\n\
                      let unit_of <- fn(a: Seconds): char { \"s\" };";
        assert_eq!(codes(source), vec!["T091"]);
    }

    #[test]
    fn test_records_with_the_same_fields_give_one_signature() {
        let source = "type Pa <- list { x: int }; type Pb <- list { x: int };\n\
                      let who <- fn(a: Pa): char { \"a\" };\n\
                      let who <- fn(a: Pb): char { \"b\" };";
        assert_eq!(codes(source), vec!["T091"]);
    }

    #[test]
    fn test_a_local_definition_may_repeat_an_outer_one() {
        let source = "let one <- fn(a: int): char { \"out\" };\n\
                      let two <- fn(a: int): char { let one <- fn(a: int): char { \"in\" }; one(a) };";
        assert!(codes(source).is_empty());
    }

    #[test]
    fn test_exported_overloads_r_cannot_tell_apart_are_rejected() {
        let source = "@export\nlet kind <- fn(a: int): char { \"a\" };\n\
                      @export\nlet kind <- fn(a: [3, int]): char { \"b\" };";
        assert_eq!(codes(source), vec!["T092"]);
    }

    #[test]
    fn test_colliding_overloads_get_their_own_names_and_direct_calls() {
        let r = r_code(
            "let join2 <- fn(a: int, b: int): char { \"int\" };\n\
             let join2 <- fn(a: int, b: char): char { \"char\" };\n\
             join2(1, \"x\");",
        );
        assert!(r.contains("`join2.integer.integer` <-"), "{r}");
        assert!(r.contains("`join2.integer.character` <-"), "{r}");
        assert!(r.contains("join2.integer.character(1L"), "{r}");
    }
}
