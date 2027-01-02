pub mod checked_assertions;
pub mod refinement_checks;
pub mod translatable;
pub mod validators;

use crate::components::context::config::Environment;
use crate::components::context::vartype::is_generated_union;
use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::language::argument_value::ArgumentValue;
use crate::components::language::format_backtick;
use crate::components::language::function_lang::Function;
use crate::components::language::operators::Op;
use crate::components::language::set_related_type_if_variable;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::language::ModulePosition;
use crate::components::language::{r_name_string, r_name_symbol};
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::array_type::ArrayType;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::transpiling::translatable::Translatable;
use crate::processes::type_checking::closure_inference;
use crate::processes::type_checking::definitions;
use crate::processes::type_checking::facets;
use crate::processes::type_checking::flatten_operator_union;
use crate::processes::type_checking::function_application::arrange_named_arguments;
use crate::processes::type_checking::function_application::array_of_functions;
use crate::processes::type_checking::function_application::chosen_parameters;
use crate::processes::type_checking::indexing::{self, Index};
use crate::processes::type_checking::missing_values;
use crate::processes::type_checking::resolve_module_member_type;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::typing;
use std::ops::ControlFlow;
use std::path::Path;
use translatable::RTranslatable;

#[cfg(not(target_arch = "wasm32"))]
use std::fs::File;
#[cfg(not(target_arch = "wasm32"))]
use std::io::Write;
#[cfg(not(target_arch = "wasm32"))]
use std::path::PathBuf;

use std::cell::RefCell;
use std::collections::HashMap;

fn has_coerce_annotation(help_data: &HelpData) -> bool {
    let Some((_, source)) = help_data.get_file_data() else {
        return false;
    };
    let Some(before) = source.get(..help_data.get_offset()) else {
        return false;
    };
    let mut end = before.rfind('\n').unwrap_or(0);
    while end > 0 {
        let start = before[..end].rfind('\n').map_or(0, |newline| newline + 1);
        let line = before[start..end].trim();
        if line == "#! coerce" {
            return true;
        }
        if !(line.is_empty() || line.starts_with('#') || matches!(line, "@pub" | "@export")) {
            break;
        }
        end = start.saturating_sub(1);
    }
    false
}

/// Render a string value as an R double-quoted literal (R's canonical string
/// form). The value is assumed to be already decoded (see
/// `parsing::elements::decode_escapes`), so this is the single place that knows
/// how to escape for the R target: backslashes and double quotes must be
/// escaped, control characters are emitted as escape sequences.
pub fn escape_r_string(s: &str) -> String {
    format!("\"{}\"", escape_r_string_content(s))
}

/// `escape_r_string` without the surrounding quotes.
fn escape_r_string_content(s: &str) -> String {
    s.replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n")
        .replace('\t', "\\t")
        .replace('\r', "\\r")
}

/// Raw `typed_vec(...)` R code for an array literal, without the trailing
/// `|> as.<TypeName>()` annotation. Used by the `Lang::Array` arm (which then
/// appends its own annotation) and by `Lang::ValidatingCast` over an array
/// literal, where the cast supplies the one meaningful annotation and the
/// literal's own would be redundant (or worse, `as.Generic()` when the
/// literal's inferred type — e.g. `[0, Empty]` for `[]` — has no registered
/// alias).
/// Atomic-representation array literal (step ③, unification_arrays.md):
/// `c(el1, …)`, or the typed empty vector (`integer(0)`, …) matching `elem`
/// when there are no elements (`c()` alone would be `NULL`, a different R
/// value entirely).
/// The R name a module member is bound under, as its own definition emits it
/// (`Lang::Variable` arm): `__` → `.` (`my__v` → `my.v`), and `_x` quoted.
/// The R name of the definition a call resolves to, when `name.Suffix` does not
/// tell the definitions of `name` apart (`UseMethod` cannot choose then).
fn chosen_definition(cont: &Context, var: &Var, args: &[Lang]) -> Option<String> {
    let name = var.get_name();
    if !definitions::has_collision(cont, &name) {
        return None;
    }
    let parameters = chosen_parameters(cont, var, args)?;
    definitions::unique_name_for(cont, &name, &parameters)
}

/// A function passed as a value names the definition the parameter expects,
/// when `name.Suffix` does not tell the definitions apart.
fn name_function_arguments(cont: &Context, vals: &[Lang], new_vals: Vec<Lang>, expected: &[Type]) -> Vec<Lang> {
    new_vals
        .into_iter()
        .enumerate()
        .map(|(i, new_val)| {
            let chosen = match (vals.get(i), expected.get(i).map(|t| reduce_type(cont, t))) {
                (Some(Lang::Variable { name, .. }), Some(Type::Function(params, _, _)))
                    if definitions::has_collision(cont, name) =>
                {
                    let params: Vec<Type> = params.iter().map(|p| p.get_type()).collect();
                    definitions::unique_name_for(cont, name, &params)
                }
                _ => None,
            };
            chosen.map_or(new_val, |name| Var::from_name(&name).to_language())
        })
        .collect()
}

fn module_member_name(v: &Var) -> String {
    r_symbol(v.get_name().replace("__", "."))
}

/// Same, with the S3 class suffix a typed function's definition carries
/// (`f.Pt`). A `__` name gets none, exactly like its definition.
fn module_member_binding(v: &Var, cont: &Context) -> String {
    if let Some(name) = definitions::unique_name_at(cont, &v.get_name(), &v.get_help_data()) {
        return format_backtick(name);
    }
    if v.contains("__") {
        module_member_name(v)
    } else {
        r_symbol(v.clone().display_type(cont).get_name())
    }
}

/// A name used as a bare R symbol. TypR identifiers may start with `_`
/// (`_x`), which R only accepts backtick-quoted — definitions already are
/// (`format_backtick`), use sites go through here.
fn r_symbol(name: String) -> String {
    if name.starts_with('_') {
        format!("`{}`", name)
    } else {
        name
    }
}

fn test_file_name_from_source(source_path: &str) -> String {
    let source_name = Path::new(source_path)
        .file_name()
        .and_then(|name| name.to_str())
        .unwrap_or("unknown");
    let source_stem = source_name.strip_suffix(".ty").unwrap_or(source_name);
    format!("test-{}.R", source_stem)
}

fn atomic_array_literal(array: &Lang, cont: &Context, elem: &Type) -> String {
    let lin_array = array
        .linearize_array()
        .iter()
        .map(|lang| lang.to_r(cont).0)
        .collect::<Vec<_>>()
        .join(", ");
    if lin_array.is_empty() {
        let empty = match elem {
            Type::Integer(_, _) => "integer(0)",
            Type::Char(_, _) => "character(0)",
            Type::Boolean(_, _) => "logical(0)",
            _ => "numeric(0)",
        };
        return empty.to_string();
    }
    format!("c({})", lin_array)
}

fn array_literal_raw(array: &Lang, cont: &Context) -> String {
    let typ = array.typing(cont).value;
    // Step ③ (unification_arrays.md): a primitive-element array is a bare R
    // atomic vector. The elements keep their scalar transpilation (`1L |>
    // as.Integer()`, …) — `c()` strips the per-element boxing classes, which
    // is exactly the representation we want.
    if let Some(elem) = cont.atomic_array_elem(&typ) {
        return atomic_array_literal(array, cont, &elem);
    }
    let dimension = ArrayType::try_from(typ)
        .expect("array literal should have an array type")
        .get_shape()
        .map(|sha| format!("c({})", sha))
        .unwrap_or_else(|| "c(0)".to_string());
    let lin_array = array
        .linearize_array()
        .iter()
        .map(|lang| lang.to_r(cont).0)
        .collect::<Vec<_>>()
        .join(", ");
    if lin_array.is_empty() {
        format!("typed_vec(dim = {})", dimension)
    } else {
        format!("typed_vec({}, dim = {})", lin_array, dimension)
    }
}

// Thread-local storage for generated files (used in WASM mode)
thread_local! {
    static GENERATED_FILES: RefCell<HashMap<String, String>> = RefCell::new(HashMap::new());
}

// Thread-local stack of roxygen2 `@include` dependencies, scoped per output file.
//
// In Project mode, `mod foo;` dependencies must surface as top-level
// `#' @include foo.R` tags in the *header* of the file that references them — a
// `#'` comment buried inside a `local({ ... })` block is not attached to any
// top-level object, so roxygen2 ignores it. Instead of emitting the tag inline,
// each external module registers its filename into the current frame; the file
// that owns that frame drains it into its header.
//
// The stack mirrors the `to_r` recursion: a new frame is pushed before
// transpiling the body of a module that writes its own file, and drained when
// that file is written. The bottom frame collects top-level (`main`) includes.
thread_local! {
    static INCLUDE_STACK: RefCell<Vec<Vec<String>>> = RefCell::new(vec![Vec::new()]);
}

/// Reset the include stack to a single empty bottom frame (call before a build).
pub fn reset_include_stack() {
    INCLUDE_STACK.with(|s| *s.borrow_mut() = vec![Vec::new()]);
}

/// Push a new frame for the body of a module that writes its own file.
fn push_include_frame() {
    INCLUDE_STACK.with(|s| s.borrow_mut().push(Vec::new()));
}

/// Pop the current frame, returning the includes collected within it.
fn pop_include_frame() -> Vec<String> {
    INCLUDE_STACK.with(|s| s.borrow_mut().pop().unwrap_or_default())
}

/// Register an `@include` target (e.g. "foo.R") into the current frame.
fn register_include(file: &str) {
    INCLUDE_STACK.with(|s| {
        if let Some(top) = s.borrow_mut().last_mut() {
            top.push(file.to_string());
        }
    });
}

/// Drain the bottom (main) frame — the top-level includes for `main.R`.
pub fn take_main_includes() -> Vec<String> {
    INCLUDE_STACK.with(|s| {
        let mut stack = s.borrow_mut();
        match stack.first_mut() {
            Some(bottom) => std::mem::take(bottom),
            None => Vec::new(),
        }
    })
}

thread_local! {
    static IMPORT_FROM_STACK: RefCell<Vec<Vec<String>>> = RefCell::new(vec![Vec::new()]);
}

pub fn reset_import_from_stack() {
    IMPORT_FROM_STACK.with(|s| *s.borrow_mut() = vec![Vec::new()]);
}

fn push_import_from_frame() {
    IMPORT_FROM_STACK.with(|s| s.borrow_mut().push(Vec::new()));
}

fn pop_import_from_frame() -> Vec<String> {
    IMPORT_FROM_STACK.with(|s| s.borrow_mut().pop().unwrap_or_default())
}

fn register_import_from(entry: &str) {
    IMPORT_FROM_STACK.with(|s| {
        if let Some(top) = s.borrow_mut().last_mut() {
            top.push(entry.to_string());
        }
    });
}

pub fn take_main_import_froms() -> Vec<String> {
    IMPORT_FROM_STACK.with(|s| {
        let mut stack = s.borrow_mut();
        match stack.first_mut() {
            Some(bottom) => std::mem::take(bottom),
            None => Vec::new(),
        }
    })
}

/// Register a generated file (used for WASM mode to capture file outputs)
pub fn register_generated_file(path: &str, content: &str) {
    GENERATED_FILES.with(|files| {
        files.borrow_mut().insert(path.to_string(), content.to_string());
    });
}

/// Get all generated files
pub fn get_generated_files() -> HashMap<String, String> {
    GENERATED_FILES.with(|files| files.borrow().clone())
}

/// Clear all generated files
pub fn clear_generated_files() {
    GENERATED_FILES.with(|files| {
        files.borrow_mut().clear();
    });
}

/// Write a file - in native mode writes to filesystem, in WASM mode stores in memory.
/// Skips the write when the file already holds the same content, so unchanged
/// outputs keep a stable mtime across builds.
#[cfg(not(target_arch = "wasm32"))]
fn write_output_file(path: &str, content: &str) -> Result<(), String> {
    use std::fs;

    // Also register in memory for consistency
    register_generated_file(path, content);

    let path_buf = PathBuf::from(path);
    if let Ok(existing) = fs::read_to_string(&path_buf) {
        if existing == content {
            return Ok(());
        }
    }
    if let Some(parent) = path_buf.parent() {
        fs::create_dir_all(parent).map_err(|e| e.to_string())?;
    }
    let mut file = File::create(&path_buf).map_err(|e| e.to_string())?;
    file.write_all(content.as_bytes()).map_err(|e| e.to_string())?;
    Ok(())
}

#[cfg(target_arch = "wasm32")]
fn write_output_file(path: &str, content: &str) -> Result<(), String> {
    register_generated_file(path, content);
    Ok(())
}

pub trait ToSome {
    fn to_some(self) -> Option<Self>
    where
        Self: Sized;
}

impl<T: Sized> ToSome for T {
    fn to_some(self) -> Option<Self> {
        Some(self)
    }
}

const JS_HEADER: &str = "";

fn to_pattern_match_statement(exp: Lang, branches: &[(Lang, Box<Lang>)], context: &Context) -> String {
    let match_var = "match_val__";
    let res = branches
        .iter()
        .enumerate()
        .map(|(id, (pattern, body))| {
            let (cond, bindings) = pattern_to_condition(pattern, match_var, context);
            let body_str = body.to_r(context).0;
            let body_with_bindings = if bindings.is_empty() {
                body_str
            } else {
                format!("{}\n{}", bindings, body_str)
            };
            if cond == "TRUE" {
                // wildcard pattern: always matches
                if id == 0 {
                    format!("{{\n{}\n}}", body_with_bindings)
                } else {
                    format!("else {{\n{}\n}}", body_with_bindings)
                }
            } else if id == 0 {
                format!("if ({}) {{\n{}\n}}", cond, body_with_bindings)
            } else {
                format!("else if ({}) {{\n{}\n}}", cond, body_with_bindings)
            }
        })
        .collect::<Vec<_>>()
        .join(" ");
    format!("{{\n{} <- {}\n{}\n}}", match_var, exp.to_r(context).0, res)
}

/// Map a Type to its corresponding R type-check function name.
/// Return the TypR lifting function name for the return type of an `@extern` function.
/// `None` means the raw R value is passed through unchanged (opaque / Any / record types).
fn extern_lift_fn(typ: &Type) -> Option<&'static str> {
    match typ {
        Type::Integer(_, _) => Some("from_int"),
        Type::Number(_, _) => Some("from_num"),
        Type::Char(_, _) => Some("from_char"),
        Type::Boolean(_, _) => Some("from_bool"),
        // Option<T> return: NULL from external fn becomes .None, any value becomes .Some(value)
        Type::Alias(name, _, _, _) if name == "Option" => Some("from_nullable"),
        _ => None,
    }
}

/// Is `typ`, as declared in the signature of a native R function, polymorphic: `Any`, a type
/// variable, an interface, or a composite type holding one of these? Only such parameters can
/// receive a value whose TypR tags differ from its static type (RFC erasure-at-the-native-boundary,
/// rule 1); a concrete parameter (`int`, `[#N, num]`) already fixes the R shape.
fn is_polymorphic_param(typ: &Type, cont: &Context) -> bool {
    match typ {
        Type::Any(_) | Type::Interface(_, _) => true,
        Type::Vec(_, _, elem, _) => is_polymorphic_param(elem, cont),
        Type::Record(fields, _) => fields.iter().any(|f| is_polymorphic_param(&f.get_type(), cont)),
        Type::Function(_, _, _) => false,
        _ if typ.has_generic() || crate::processes::type_checking::signature_normalization::has_bounded(typ) => true,
        Type::Alias(_, _, _, _) => {
            let reduced = typ.reduce(cont);
            !matches!(reduced, Type::Alias(_, _, _, _)) && reduced != *typ && is_polymorphic_param(&reduced, cont)
        }
        _ => false,
    }
}

/// `as.T` (no parentheses) re-tagging a value with `typ`, or `None` when TypR attaches no S3 tag
/// to it (generics, foreign values, atomic arrays).
fn retag_fn(typ: &Type, cont: &Context) -> Option<String> {
    let annotation = cont.get_type_anotation(typ);
    let name = annotation.strip_suffix("()")?;
    (name != "identity" && name != "typr_as_Generic").then(|| name.to_string())
}

/// The `typr_as_T()` that `as! T` applies after validation. `validate_T` only
/// checks: a value that comes from R has no TypR class yet, and S3 would find no
/// method for it. `None` when `T` dispatches on the class R already gives.
fn cast_label(type_name: &str, cont: &Context) -> Option<String> {
    let alias = Type::Alias(type_name.to_string(), vec![], false, HelpData::default());
    let labelled = match reduce_type(cont, &alias) {
        Type::Record(_, _) | Type::Alias(_, _, _, _) | Type::Vec(VecType::DataFrame, _, _, _) => true,
        ref typ @ Type::Vec(ref vec_type, _, _, _) => !vec_type.is_vector() && cont.atomic_array_elem(typ).is_none(),
        typ => facets::record_facet(cont, &typ).is_some(),
    };
    let annotation = cont.get_type_anotation(&alias);
    (labelled && annotation != "identity()").then_some(annotation)
}

/// The classes R gives to the bare values of a union that holds primitives
/// (`int | null`), or of an array of such a union with `na`. No value carries
/// the class of the union itself.
fn bare_member_classes(typ: &Type, cont: &Context) -> Vec<&'static str> {
    let reduced = reduce_type(cont, typ);
    // `[(num | na)]` is a bare vector for R: its class is the one of `[num]`,
    // or `logical` when it holds nothing but `NA`.
    if let Type::Vec(kind, _, elem, _) = &reduced {
        let members = flatten_operator_union(&reduce_type(cont, elem));
        let has_na = members.iter().any(|m| matches!(m, Type::NA(_)));
        let classes = bare_member_classes(elem, cont);
        let is_bare =
            has_na && classes.len() <= 2 && members.iter().all(|m| m.is_primitive() || matches!(m, Type::NA(_)));
        return if is_bare && !matches!(kind, VecType::DataFrame) {
            classes
        } else {
            Vec::new()
        };
    }
    if !matches!(reduced, Type::Operator(TypeOperator::Union, _, _, _)) {
        return Vec::new();
    }
    let mut classes: Vec<&'static str> = flatten_operator_union(&reduced)
        .iter()
        .filter_map(|member| match member {
            Type::Refined(base, _, _) => Some((**base).clone()),
            other => Some(other.clone()),
        })
        .filter_map(|member| match member {
            Type::Integer(_, _) => Some("integer"),
            Type::Number(_, _) => Some("numeric"),
            Type::Char(_, _) => Some("character"),
            Type::Boolean(_, _) | Type::NA(_) => Some("logical"),
            Type::Null(_) => Some("NULL"),
            _ => None,
        })
        .collect();
    classes.sort_unstable();
    classes.dedup();
    classes
}

/// Whether a function body is one `R { ... }` block and nothing else.
fn is_r_block_body(body: &Lang) -> bool {
    match body {
        Lang::RBlock { .. } => true,
        Lang::Scope { body, .. } | Lang::Lines { value: body, .. } => {
            matches!(body.as_slice(), [only] if is_r_block_body(only))
        }
        _ => false,
    }
}

/// Rule 2: the R function returns a value typed by a type variable of its signature that this call
/// site instantiates with a tagged type (an alias): put the tag, and so the validator, back.
fn retag_native_result(call: String, declared: &Type, instantiated: &Type, cont: &Context) -> String {
    if !is_polymorphic_param(declared, cont) || !matches!(instantiated, Type::Alias(_, _, _, _)) {
        return call;
    }
    match retag_fn(instantiated, cont) {
        Some(f) => format!("{} |> {}()", call, f),
        None => call,
    }
}

/// Rule 3: a TypR function handed to a native R function. R calls it with bare values and keeps
/// what it returns, so the wrapper re-tags each parameter with its declared type (dispatch and
/// validators need the tags) and erases the result.
fn wrap_callback_for_native(val: &Lang, cont: &Context) -> Option<String> {
    let fn_t = FunctionType::try_from(val.typing(cont).value).ok()?;
    let params = fn_t.get_param_types();
    if params.is_empty() {
        return None;
    }
    let names: Vec<String> = if params.len() == 1 {
        vec!["x".to_string()]
    } else {
        (1..=params.len()).map(|i| format!("x{}", i)).collect()
    };
    // A named function is called through its generic (`move`), not the method the argument was
    // resolved to (`move.Coords`): the wrapper re-tags, so S3 dispatch finds the method again.
    let callee = match Var::from_language(val.clone()) {
        Some(var) if matches!(val, Lang::Variable { .. }) => r_symbol(var.get_name().replace("__", ".")),
        _ => format!("({})", val.to_r(cont).0),
    };
    let call_args = names
        .iter()
        .zip(params.iter())
        .map(|(n, t)| match retag_fn(t, cont) {
            Some(f) => format!("{}({})", f, n),
            None => n.clone(),
        })
        .collect::<Vec<_>>()
        .join(", ");
    Some(format!(
        "function({}) erase({}({}))",
        names.join(", "),
        callee,
        call_args
    ))
}

/// The cast a function given as first argument needs for `UseMethod` to find
/// `callee.FunctionN`. A closure has no TypR class of its own, and neither does
/// a variable that holds one. `None` when the callee does not dispatch on a
/// function, or when the argument already has that class.
fn dispatch_cast(callee: &Var, args: &[Lang], cont: &Context) -> Option<String> {
    let first = args.first()?;
    let typ = match first {
        Lang::Lambda { .. } => closure_inference::typing_closure(cont, first, None).value,
        // A variable that holds a closure may carry no more than `UnknownFunction`.
        Lang::Variable { name, .. } => match typing(cont, first).value {
            typ @ Type::Function(..) => typ,
            typ => cont
                .get_functions_from_name(name)
                .first()
                .map_or(typ, |(_, t)| t.clone()),
        },
        Lang::Function { .. } | Lang::FunctionApp { .. } => typing(cont, first).value,
        _ => return None,
    };
    if !cont.has_dispatch_stub(&callee.get_name()) || !matches!(reduce_type(cont, &typ), Type::Function(..)) {
        return None;
    }
    let expected: Vec<Type> = callee
        .get_functions_from_name(cont)
        .iter()
        .filter_map(|signature| signature.get_first_param())
        .filter(|param| matches!(reduce_type(cont, param), Type::Function(..)))
        .collect();
    let accepts = |param: &&Type| {
        let open = match first {
            Lang::Variable { name, .. } => cont.open_closures.get(name),
            _ => None,
        };
        let given = match first {
            Lang::Variable { .. } if open.is_some() => open.map_or_else(
                || typ.clone(),
                |c| closure_inference::typing_closure(&c.context, &c.lambda, Some(*param)).value,
            ),
            Lang::Lambda { .. } => closure_inference::typing_closure(cont, first, Some(*param)).value,
            _ => closure_inference::instantiate_function(cont, &typ, param).unwrap_or_else(|| typ.clone()),
        };
        given.is_subtype_raw(&reduce_type(cont, param), cont) || given.is_subtype_raw(param, cont)
    };
    let param = match expected.as_slice() {
        [only] => only,
        several => several.iter().find(accepts)?,
    };
    if reduce_type(cont, param).has_generic() {
        return None;
    }
    let cast = format!("typr_as_{}()", cont.get_class_unquoted(param));
    let is_classed = match first {
        Lang::Function { .. } => true,
        // A function defined with `fn` is named after its method (`f.integer`).
        Lang::Variable { name, .. } => r_symbol(name.replace("__", ".")) != first.to_r(cont).0,
        _ => false,
    };
    (!is_classed || cont.get_type_anotation(&typ) != cast).then_some(cast)
}

/// Native-call argument: rule 3 for a function, rule 1 for a polymorphic parameter, otherwise as is.
fn native_argument(
    original: &Lang,
    prepared: &Lang,
    declared: Option<&Type>,
    lower: bool,
    cont: &Context,
) -> (String, Context) {
    if let Some(wrapper) = wrap_callback_for_native(original, cont) {
        return (wrapper, cont.clone());
    }
    // A named argument (`envir = x`) keeps its name outside the boundary
    // wrappers: `envir = erase(to_native(x))`, never `to_native(envir = x)`.
    let (name, inner) = match prepared {
        Lang::KeyValue { key, value, .. } => (Some(key.clone()), value.as_ref()),
        _ => (None, prepared),
    };
    let (code, c2) = inner.to_r(cont);
    let code = if lower { format!("to_native({})", code) } else { code };
    let erased = declared.map(|t| is_polymorphic_param(t, cont)).unwrap_or(false);
    let code = if erased { format!("erase({})", code) } else { code };
    (
        match name {
            Some(n) => format!("{} = {}", n, code),
            None => code,
        },
        c2,
    )
}

fn type_to_r_check(typ: &Type) -> Option<&'static str> {
    match typ {
        Type::Integer(_, _) => Some("is.integer"),
        Type::Boolean(_, _) => Some("is.logical"),
        Type::Number(_, _) => Some("is.numeric"),
        Type::Char(_, _) => Some("is.character"),
        Type::Null(_) => Some("is.null"),
        _ => None,
    }
}

/// R class a value of `typ` is expected to carry at runtime, used by record
/// validators to check field types via `inherits`. Relies on monomorphisation:
/// every value already carries its type's class. Returns `None` for types with
/// no reliable nominal class (generics, functions, unions…), in which case the
/// field is only checked for presence.
fn record_field_class(typ: &Type, cont: &Context) -> Option<String> {
    match typ {
        Type::Integer(_, _) => Some("integer".to_string()),
        Type::Number(_, _) => Some("numeric".to_string()),
        Type::Char(_, _) => Some("character".to_string()),
        Type::Boolean(_, _) => Some("logical".to_string()),
        Type::Alias(name, _, _, _) => match cont.aliases().find(|(var, _)| var.get_name() == *name).map(|(_, t)| t) {
            // Record aliases carry their alias name as the S3 class.
            Some(Type::Record(_, _)) => Some(name.clone()),
            // Primitive aliases (e.g. `type Meters <- int`) carry the underlying
            // R class — no constructor adds the alias name as a class.
            Some(inner) => record_field_class(inner, cont),
            None => None,
        },
        _ => None,
    }
}

/// S3 class-vector fragment (e.g. `, "B", "C"`) for the other array aliases
/// that `typ` (an array alias's underlying `[N, T]` type) is a proper
/// subtype of. Array subtyping (`Type::is_subtype_raw`) already accepts a
/// concrete length or element against a more general one — `[3, int] <:
/// [Any, int]` and `[3, int] <: [#N, int]` — so a value built through the
/// former alias's constructor should also carry the latter alias name(s) in
/// its class vector, mirroring the record-alias supertype injection above
/// (`supertype_entries`) so that functions dispatching on the supertype
/// alias also apply to the subtype's values. Aliases that are mutually
/// subtypes (structurally identical arrays under different names) are
/// excluded, same rationale as the record case's `other_fields != *fields`.
/// Most-specific supertype first (`A <: B` puts `A`'s name before `B`'s),
/// ties broken by name for determinism.
///
/// Unlike the record-alias interface search above, candidates are *not*
/// filtered on `has_generic()`: an open-length array alias like `[#N, int]`
/// has a fixed runtime class (its own alias name) even though `IndexGen`
/// counts as a generic, and is exactly the kind of supertype this is meant
/// to catch — `is_subtype_raw` below already rejects any candidate whose
/// index/element doesn't actually accept `typ`'s.
fn array_supertype_class_str(name: &str, typ: &Type, cont: &Context) -> String {
    let mut entries: Vec<(String, Type)> = cont
        .aliases()
        .filter(|(var, _)| var.get_name() != name)
        .filter(|(_, other_typ)| matches!(other_typ, Type::Vec(_, _, _, _)))
        .filter(|(_, other_typ)| typ.is_subtype_raw(other_typ, cont) && !other_typ.is_subtype_raw(typ, cont))
        .map(|(var, other_typ)| (var.get_name(), other_typ.clone()))
        .collect();
    entries.sort_by(|(name_a, a), (name_b, b)| {
        if a.is_subtype_raw(b, cont) {
            std::cmp::Ordering::Less
        } else if b.is_subtype_raw(a, cont) {
            std::cmp::Ordering::Greater
        } else {
            name_a.cmp(name_b)
        }
    });
    let names: Vec<String> = entries.iter().map(|(n, _)| format!("\"{n}\"")).collect();
    if names.is_empty() {
        String::new()
    } else {
        format!(", {}", names.join(", "))
    }
}

/// Find the name of a union alias that declares a tag variant called
/// `tag_name`. Used by the `Lang::Tag` literal to enrich its runtime class
/// with the union name (canonical representation, see
/// `validation_variant_d_union.md` §2). Returns `None` for standalone tags
/// (no declared union). A union the program names is preferred to the
/// `Union0` the compiler makes for an unnamed one: methods are registered
/// under the declared name.
fn find_union_for_tag(tag_name: &str, cont: &Context) -> Option<String> {
    let mut names = cont.aliases().filter_map(|(var, typ)| {
        let is_union = matches!(
            typ,
            Type::Operator(crate::components::r#type::type_operator::TypeOperator::Union, _, _, _)
        );
        if !is_union {
            return None;
        }
        let declares_tag = flatten_operator_union(typ)
            .iter()
            .any(|m| matches!(m, Type::Tag(n, _, _) if n == tag_name));
        declares_tag.then(|| var.get_name())
    });
    let first = names.next()?;
    if !is_generated_union(&first) {
        return Some(first);
    }
    Some(names.find(|name| !is_generated_union(name)).unwrap_or(first))
}

/// Build the structural body-validation block for a tag's payload, shared by
/// standalone tag aliases (`type Hello <- .Hello(char)`) and union variants.
/// `name` is the type/variant name used in error messages; `inner_type` is the
/// declared payload type. An empty payload (`.Nothing`) yields an empty block.
fn tag_body_validation(name: &str, inner_type: &Type) -> String {
    match inner_type {
        Type::Empty(_) => String::new(),
        Type::Integer(tint, _) => {
            use crate::components::r#type::tint::Tint;
            let null_check = format!("\n  if (is.null(x[[\"body\"]])) stop(\"Validation failed for type {name}: missing 'body' field\")\n  if (!is.integer(x[[\"body\"]])) stop(\"Validation failed for type {name}: body must be int\")");
            match tint {
                Tint::Val(i) => format!("{null_check}\n  if (x[[\"body\"]] != {i}L) stop(\"Validation failed for type {name}: body must be literal {i}\")"),
                Tint::Unknown => null_check,
            }
        }
        Type::Char(tchar, _) => {
            use crate::components::r#type::tchar::Tchar;
            let null_check = format!("\n  if (is.null(x[[\"body\"]])) stop(\"Validation failed for type {name}: missing 'body' field\")\n  if (!is.character(x[[\"body\"]])) stop(\"Validation failed for type {name}: body must be char\")");
            match tchar {
                Tchar::Val(s) => format!("{null_check}\n  if (x[[\"body\"]] != '{s}') stop(\"Validation failed for type {name}: body must be literal '{s}'\")"),
                Tchar::Unknown => null_check,
            }
        }
        Type::Boolean(tbool, _) => {
            use crate::components::r#type::tbool::Tbool;
            let null_check = format!("\n  if (is.null(x[[\"body\"]])) stop(\"Validation failed for type {name}: missing 'body' field\")\n  if (!is.logical(x[[\"body\"]])) stop(\"Validation failed for type {name}: body must be bool\")");
            match tbool {
                Tbool::Val(b) => {
                    let r_val = if *b { "TRUE" } else { "FALSE" };
                    format!("{null_check}\n  if (x[[\"body\"]] != {r_val}) stop(\"Validation failed for type {name}: body must be literal {r_val}\")")
                }
                Tbool::Unknown => null_check,
            }
        }
        Type::Number(tnum, _) => {
            use crate::components::r#type::tnumber::Tnum;
            let null_check = format!("\n  if (is.null(x[[\"body\"]])) stop(\"Validation failed for type {name}: missing 'body' field\")\n  if (!is.numeric(x[[\"body\"]])) stop(\"Validation failed for type {name}: body must be num\")");
            match tnum {
                Tnum::Val(v) => format!("{null_check}\n  if (x[[\"body\"]] != {v}) stop(\"Validation failed for type {name}: body must be literal {v}\")"),
                Tnum::Unknown => null_check,
            }
        }
        Type::Alias(alias_name, _, _, _) => format!(
            "\n  if (is.null(x[[\"body\"]])) stop(\"Validation failed for type {name}: missing 'body' field\")\n  validate_{alias_name}(x[[\"body\"]])"
        ),
        _ => format!(
            "\n  if (is.null(x[[\"body\"]])) stop(\"Validation failed for type {name}: missing 'body' field\")"
        ),
    }
}

/// Emit the full constructor/annotator/validator pipeline for a single tag
/// variant `V` of union `U`, in the canonical representation
/// (`structure(list("V", body = p), class = c("V", "U", "Tag", "list"))`).
/// Mirrors the record pipeline (see `Lang::Alias` / `Type::Record`).
fn tag_variant_pipeline(variant_name: &str, union_name: &str, inner_type: &Type, cont: &Context) -> String {
    let is_empty = matches!(inner_type, Type::Empty(_));
    // Constructor: build the raw value, then delegate entirely to the
    // annotator. It neither sets the class nor validates.
    let constructor = if is_empty {
        format!("{variant_name} <- function() {{\n  x <- list(\"{variant_name}\")\n  typr_as_{variant_name}(x)\n}}")
    } else {
        format!(
            "{variant_name} <- function(x) {{\n  v <- list(\"{variant_name}\", body = x)\n  typr_as_{variant_name}(v)\n}}"
        )
    };
    // Annotator: single entry point. Sets the class idempotently, then runs
    // the internal validator and the user validator (`validate` S3 generic,
    // which dispatches to `validate.{variant_name}` then `validate.{union_name}`).
    let annotator = format!(
        "typr_as_{variant_name} <- function(x) {{\n  if (!inherits(x, \"{variant_name}\")) class(x) <- c(\"{variant_name}\", \"{union_name}\", \"Tag\", \"list\")\n  x <- validate_{variant_name}(x)\n  x <- validate(x)\n  x\n}}{public}", public = cont.public_coercer(variant_name)
    );
    // Internal validator: pure structural invariants (tag identity + payload).
    let body_validation = tag_body_validation(variant_name, inner_type);
    let validator = format!(
        "validate_{variant_name} <- function(x) {{\n  if (x[[1]] != '{variant_name}') stop(\"Validation failed for type {variant_name}: expected tag '{variant_name}'\")\n{body_validation}\n  x\n}}"
    );
    format!("{constructor}\n{annotator}\n{validator}")
}

fn pattern_to_condition(pattern: &Lang, match_var: &str, _context: &Context) -> (String, String) {
    match pattern {
        // Tag with a binding variable: .Some(a)
        Lang::Tag { name, value: inner, .. } => {
            let cond = format!("{}[[1]] == '{}'", match_var, name);
            match inner.as_ref() {
                Lang::Variable { name: var_name, .. } => {
                    let binding = format!("{} <- {}[[\"body\"]]", var_name, match_var);
                    (cond, binding)
                }
                Lang::Empty(_) => (cond, String::new()),
                _ => (cond, String::new()),
            }
        }
        // Type pattern: x as int
        Lang::TypePattern {
            variable_name: var_name,
            matched_type: typ,
            ..
        } => {
            let check_fn = type_to_r_check(typ).unwrap_or("is.logical");
            let cond = format!("{}({})", check_fn, match_var);
            let binding = format!("{} <- {}", var_name, match_var);
            (cond, binding)
        }
        // Tuple pattern: :{a, b, c}
        Lang::Tuple { value: elements, .. } => {
            let cond = format!(
                "inherits({}, 'Tuple') && length({}) == {}",
                match_var,
                match_var,
                elements.len()
            );
            let bindings: Vec<String> = elements
                .iter()
                .enumerate()
                .filter_map(|(i, elem)| {
                    if let Lang::Variable { name: var_name, .. } = elem {
                        if var_name == "_" {
                            None
                        } else {
                            Some(format!("{} <- {}[[{}]]", var_name, match_var, i + 1))
                        }
                    } else {
                        None
                    }
                })
                .collect();
            (cond, bindings.join("\n"))
        }
        // List/record pattern: :{nom: n, age: a}
        Lang::List { value: fields, .. } => {
            let conditions: Vec<String> = fields
                .iter()
                .map(|arg_val: &ArgumentValue| {
                    format!(
                        "!is.null({}[[\"{}\"]])",
                        match_var,
                        r_name_string(&arg_val.get_argument())
                    )
                })
                .collect();
            let cond = if conditions.is_empty() {
                "is.list(".to_string() + match_var + ")"
            } else {
                format!("is.list({}) && {}", match_var, conditions.join(" && "))
            };
            let bindings: Vec<String> = fields
                .iter()
                .filter_map(|arg_val| {
                    if let Lang::Variable { name: var_name, .. } = &arg_val.get_value() {
                        Some(format!(
                            "{} <- {}[[\"{}\"]]",
                            var_name,
                            match_var,
                            r_name_string(&arg_val.get_argument())
                        ))
                    } else {
                        None
                    }
                })
                .collect();
            (cond, bindings.join("\n"))
        }
        // DataFrame pattern: data_frame(col1 = x, col2 = y)
        Lang::DataFrame { value: fields, .. } => {
            let conditions: Vec<String> = fields
                .iter()
                .map(|arg_val: &ArgumentValue| {
                    format!(
                        "!is.null({}[[\"{}\"]])",
                        match_var,
                        r_name_string(&arg_val.get_argument())
                    )
                })
                .collect();
            let cond = if conditions.is_empty() {
                "is.data.frame(".to_string() + match_var + ")"
            } else {
                format!("is.data.frame({}) && {}", match_var, conditions.join(" && "))
            };
            let bindings: Vec<String> = fields
                .iter()
                .filter_map(|arg_val| {
                    if let Lang::Variable { name: var_name, .. } = &arg_val.get_value() {
                        Some(format!(
                            "{} <- {}[[\"{}\"]]",
                            var_name,
                            match_var,
                            r_name_string(&arg_val.get_argument())
                        ))
                    } else {
                        None
                    }
                })
                .collect();
            (cond, bindings.join("\n"))
        }
        // Wildcard: _
        Lang::Variable { name, .. } if name == "_" => ("TRUE".to_string(), String::new()),
        // Other variable: bind the whole value
        Lang::Variable { name, .. } => {
            let binding = format!("{} <- {}", name, match_var);
            ("TRUE".to_string(), binding)
        }
        _ => ("TRUE".to_string(), String::new()),
    }
}

impl RTranslatable<(String, Context)> for Lang {
    /// Dispatches on the variant; each arm is a single call. A body written
    /// inline here grows the frame of every nested expression in a debug
    /// build (about 285 KiB before the split, enough to overflow a 2 MiB test
    /// thread): add new arms as a method of the `impl Lang` block below.
    fn to_r(&self, cont: &Context) -> (String, Context) {
        let result = match self {
            Lang::Bool { .. } => self.to_r_bool(cont),
            Lang::Number { .. } => self.to_r_number(cont),
            Lang::Integer { .. } => self.to_r_integer(cont),
            Lang::Char { .. } => self.to_r_char(cont),
            Lang::Operator {
                operator: Op::Dot(_) | Op::Pipe(_),
                ..
            } => self.to_r_dot_pipe(cont),
            Lang::Operator {
                operator: Op::Dollar(_),
                ..
            } => self.to_r_dollar(cont),
            Lang::Operator { .. } => self.to_r_operator(cont),
            Lang::Scope { .. } => self.to_r_scope(cont),
            Lang::Function { .. } => self.to_r_function(cont),
            Lang::Variable { .. } => self.to_r_variable(cont),
            Lang::FunctionApp { .. } => match self.to_r_function_app(cont) {
                ControlFlow::Break(done) => return done,
                ControlFlow::Continue(result) => result,
            },
            Lang::VecFunctionApp { .. } => self.to_r_vec_function_app(cont),
            Lang::ArrayIndexing { .. } => self.to_r_array_indexing(cont),
            Lang::Let { .. } => self.to_r_let(cont),
            Lang::Array { .. } => self.to_r_array(cont),
            Lang::List { spreads, .. } if spreads.is_empty() => match self.to_r_record_literal(cont) {
                ControlFlow::Break(done) => return done,
                ControlFlow::Continue(result) => result,
            },
            // Record literal with one or more `...source` spreads
            // (spread_operator2.md): merge spreads sequentially into `base`
            // with the runtime `spread()` helper, then apply explicit
            // fields as the final override — never via static field
            // expansion, so unknown/row-polymorphic fields carried by the
            // runtime value of `source` are preserved (§5-§7).
            Lang::List { .. } => match self.to_r_record_spread(cont) {
                ControlFlow::Break(done) => return done,
                ControlFlow::Continue(result) => result,
            },
            Lang::DataFrame { .. } => self.to_r_data_frame(cont),
            Lang::If { else_block: els, .. } if els == &Box::new(Lang::Empty(HelpData::default())) => {
                self.to_r_if_without_else(cont)
            }
            Lang::If { .. } => self.to_r_if(cont),
            Lang::Tuple { .. } => self.to_r_tuple(cont),
            Lang::Assign { .. } => self.to_r_assign(cont),
            Lang::Tag { .. } => self.to_r_tag(cont),
            // `return X` is a syntax error in R — `return` is an ordinary
            // function there, not a statement keyword, so the argument must
            // be parenthesized (`return(X)`).
            Lang::Return { .. } => self.to_r_return(cont),
            Lang::Lambda { .. } => self.to_r_lambda(cont),
            Lang::Match { .. } => self.to_r_match(cont),
            Lang::ForLoop { .. } => self.to_r_for_loop(cont),
            Lang::RFunction { .. } => self.to_r_r_function(cont),
            Lang::ExternBlock { .. } => self.to_r_extern_block(cont),
            Lang::Alias { .. } => self.to_r_alias(cont),
            Lang::UnionConstructor { .. } => self.to_r_union_constructor(cont),
            Lang::Vector { .. } => self.to_r_vector(cont),
            Lang::Sequence { .. } => self.to_r_sequence(cont),
            Lang::TestBlock { .. } => self.to_r_test_block(cont),
            Lang::JSBlock(..) => self.to_r_js_block(cont),
            Lang::WhileLoop { .. } => self.to_r_while_loop(cont),
            Lang::Module { .. } => self.to_r_module(cont),
            Lang::UseModule { .. } => self.to_r_use_module(cont),
            Lang::ImportFrom { .. } => self.to_r_import_from(cont),
            // `Self:{ field = expr, ...base }` (generic_constructor.md §5):
            // resolve the actual R constructor straight from `base`'s type
            // rather than from the literal name "Self" — by the
            // type-checking rule `base`'s type is always Self or a subtype
            // of it, so this is exactly the constructor that should run.
            Lang::ConstructorCall { type_name, .. } if type_name == "Self" => self.to_r_self_constructor(cont),
            Lang::ConstructorCall { spreads, .. } if !spreads.is_empty() => self.to_r_spread_constructor(cont),
            Lang::ConstructorCall { .. } => self.to_r_constructor_call(cont),
            Lang::ArrayConstructorCall { .. } => self.to_r_array_constructor_call(cont),
            // `PartialApp` is desugared into a `Lang::Function` during typing and
            // normally never reaches transpilation — except when an enclosing
            // node re-transpiles its *original* parsed body (the `Lang::Module`
            // arm above renders `body.iter()`, not the typed AST). Desugar on
            // the fly here; the guard keeps a failed desugaring (unknown
            // function) from recursing back into this arm.
            Lang::PartialApp { .. } => self.to_r_partial_app(cont),
            Lang::ValidatingCast { .. } => self.to_r_validating_cast(cont),
            _ => self.to_r_leaf(cont),
        };

        // --checked (soundness_transpilation.md Phase A): assert the class
        // vector a constructor call produces matches its declared type.
        // Single insertion point covering all three `Lang::ConstructorCall`
        // arms above (Self-spread, runtime-spread, plain) rather than
        // touching each one — `self.typing(cont)` mirrors the existing
        // `Lang::Array` arm's own re-typing for its output annotation.
        let result = if cont.get_checked_mode() {
            if let Lang::ConstructorCall { type_name, .. } = self {
                let (r_code, r_cont) = result;
                let typ = self.typing(cont).value;
                let loc = self.get_help_data();
                let what = format!("constructor {}", type_name);
                let wrapped = checked_assertions::wrap_checked(&r_cont, r_code, &typ, &loc, &what);
                (wrapped, r_cont)
            } else {
                result
            }
        } else {
            result
        };

        // Refinement the type checker could not prove at this boundary (`let`
        // initialiser, call argument; `refinement_check::coerce_to`): the
        // obligation is keyed by this expression's span. Single insertion
        // point, so every boundary kind shares it.
        let (r_code, r_cont) = result;
        // `Lines`/`Scope`/`If`/`Return` share their span with the expression
        // they hand the position to, which does the wrapping.
        let r_code = if matches!(
            self,
            Lang::Lines { .. } | Lang::Scope { .. } | Lang::If { .. } | Lang::Return { .. }
        ) {
            r_code
        } else {
            refinement_checks::wrap_obligation(cont, r_code, &self.get_help_data())
        };
        (r_code, r_cont)
    }
}

/// The arms of `<Lang as RTranslatable>::to_r`, one `#[inline(never)]` method
/// each so that the dispatcher frame, entered once per nested expression,
/// stays small in a debug build (see `typing_impl` in type_checking).
impl Lang {
    /// The one-line arms of `to_r`, and its fallback for every other variant.
    #[inline(never)]
    fn to_r_leaf(&self, cont: &Context) -> (String, Context) {
        match self {
            Lang::GenFunc { name: func, .. } => (format!("function(x, ...) UseMethod('{}')", func), cont.clone()),
            Lang::Comment { value: txt, .. } => ("#".to_string() + txt, cont.clone()),
            Lang::Null(_) => ("NULL".to_string(), cont.clone()),
            Lang::Empty(_) => ("NA".to_string(), cont.clone()),
            Lang::Lines { value: exps, .. } => Translatable::from(cont.clone()).join(exps, "\n").into(),
            Lang::VecBlock { value: bloc, .. } => (bloc.to_string(), cont.clone()),
            Lang::RBlock { value: bloc, .. } => (bloc.to_string(), cont.clone()),
            Lang::Library { value: name, .. } => (format!("library({})", name), cont.clone()),
            Lang::Exp { value: exp, .. } => (exp.clone(), cont.clone()),
            Lang::Signature { .. } => ("".to_string(), cont.clone()),
            Lang::TypeConstructor { .. } => ("".to_string(), cont.clone()),
            Lang::KeyValue { key: k, value: v, .. } => (format!("{} = {}", k, v.to_r(cont).0), cont.clone()),
            Lang::Not { value: exp, .. } => (format!("!{}", exp.to_r(cont).0), cont.clone()),
            Lang::Neg { value: exp, .. } => {
                let operand = exp.to_r(cont).0;
                // R's unary minus binds tighter than `|>`, which casts are emitted with.
                let operand = if operand.contains("|>") {
                    format!("({operand})")
                } else {
                    operand
                };
                (format!("-{operand}"), cont.clone())
            }
            Lang::Loop { body, .. } => (format!("while (TRUE) {{\n{}\n}}", body.to_r(cont).0), cont.clone()),
            Lang::Break(_) => ("break".to_string(), cont.clone()),
            Lang::Next(_) => ("next".to_string(), cont.clone()),
            Lang::NA(_) => ("NA".to_string(), cont.clone()),
            Lang::ModuleImport { .. } => ("".to_string(), cont.clone()),
            Lang::Import { .. } | Lang::Test { .. } | Lang::Use { .. } => ("".to_string(), cont.clone()),
            _ => ("".to_string(), cont.clone()),
        }
    }

    #[inline(never)]
    fn to_r_bool(&self, cont: &Context) -> (String, Context) {
        let Lang::Bool { value: b, .. } = self else {
            unreachable!("to_r_bool: called on a non-matching expression")
        };
        let (typ, _, _) = typing(cont, self).to_tuple();
        let anotation = cont.get_type_anotation(&typ);
        (
            format!("{} |> {}", b.to_string().to_uppercase(), anotation),
            cont.clone(),
        )
    }

    #[inline(never)]
    fn to_r_number(&self, cont: &Context) -> (String, Context) {
        let Lang::Number { value: n, .. } = self else {
            unreachable!("to_r_number: called on a non-matching expression")
        };
        let (typ, _, _) = typing(cont, self).to_tuple();
        let anotation = cont.get_type_anotation(&typ);
        (format!("{} |> {}", n, anotation), cont.clone())
    }

    #[inline(never)]
    fn to_r_integer(&self, cont: &Context) -> (String, Context) {
        let Lang::Integer { value: i, .. } = self else {
            unreachable!("to_r_integer: called on a non-matching expression")
        };
        let (typ, _, _) = typing(cont, self).to_tuple();
        let anotation = cont.get_type_anotation(&typ);
        (format!("{}L |> {}", i, anotation), cont.clone())
    }

    #[inline(never)]
    fn to_r_char(&self, cont: &Context) -> (String, Context) {
        let Lang::Char { value: s, .. } = self else {
            unreachable!("to_r_char: called on a non-matching expression")
        };
        let (typ, _, _) = typing(cont, self).to_tuple();
        let anotation = cont.get_type_anotation(&typ);
        (format!("{} |> {}", escape_r_string(s), anotation), cont.clone())
    }

    #[inline(never)]
    fn to_r_dot_pipe(&self, cont: &Context) -> (String, Context) {
        let Lang::Operator {
            operator: op @ (Op::Dot(_) | Op::Pipe(_)),
            rhs: e1,
            lhs: e2,
            ..
        } = self
        else {
            unreachable!("to_r_dot_pipe: called on a non-matching expression")
        };
        // `rhs` is the syntactic-left operand, `lhs` is the
        // syntactic-right operand (same convention as `Op::Dollar`
        // and the generic operator case below: `e1.to_r() <op>
        // e2.to_r()`). For plain field access (`p.x`, `e2` a bare
        // `Lang::Variable` field name and `e1` not an `Integer`),
        // that means the receiver `e1` must render first:
        // `e1[['e2']]`, not `e2[['e1']]`. The `Lang::Integer`
        // sub-case is the synthetic tuple-destructuring node built
        // in `parsing/mod.rs` (`rhs: Integer(index), lhs: tmp_var`),
        // which already has the receiver/index roles swapped
        // relative to that convention on purpose — left as-is, and
        // `Op::Pipe` keeps its prior (separate, untouched) ordering
        // since a bare-variable pipe target (`a |> f`) means
        // something else entirely (`f(a)`, not field indexing).
        let is_dot = matches!(op, Op::Dot(_));
        let e1 = (**e1).clone();
        let e2 = (**e2).clone();
        match e2.clone() {
            Lang::Variable { .. } => match e1 {
                Lang::Integer { .. } => Translatable::from(cont.clone())
                    .to_r(&e2)
                    .add("[[")
                    .to_r(&e1)
                    .add("]]")
                    .into(),
                // The field name is a string here, not a symbol: no
                // backticks, no S3 suffix — only `__` → `.`.
                _ if is_dot => {
                    let field = match &e2 {
                        Lang::Variable { name, .. } => r_name_string(name),
                        _ => unreachable!(),
                    };
                    // R's own read, where the program redefines `[[`.
                    if indexing::defines(cont, &typing(cont, &e1).value, indexing::ELEMENT) {
                        let (receiver, _) = e1.to_r(cont);
                        return (format!(".subset2({receiver}, '{field}')"), cont.clone());
                    }
                    Translatable::from(cont.clone())
                        .to_r(&e1)
                        .add(&format!("[['{}']]", field))
                        .into()
                }
                _ => Translatable::from(cont.clone())
                    .to_r(&e2)
                    .add("[['")
                    .to_r(&e1)
                    .add("']]")
                    .into(),
            },
            Lang::List { value: fields, .. } => {
                let at = fields[0].clone();
                Translatable::from(cont.clone())
                    .add("within(")
                    .to_r(&e2)
                    .add(", { ")
                    .add(&at.get_argument())
                    .add(" <- ")
                    .to_r(&at.get_value())
                    .add(" })")
                    .into()
            }
            Lang::DataFrame { value: fields, .. } => {
                let at = fields[0].clone();
                Translatable::from(cont.clone())
                    .add("within(")
                    .to_r(&e2)
                    .add(", { ")
                    .add(&at.get_argument())
                    .add(" <- ")
                    .to_r(&at.get_value())
                    .add(" })")
                    .into()
            }
            Lang::FunctionApp {
                identifier: var,
                arguments: v,
                help_data: h,
            } => {
                let v = [e1].iter().chain(v.iter()).cloned().collect();
                Lang::FunctionApp {
                    identifier: var,
                    arguments: v,
                    help_data: h,
                }
                .to_r(cont)
            }
            _ => Translatable::from(cont.clone())
                .to_r(&e2)
                .add("[[")
                .add("]]")
                .to_r(&e1)
                .into(),
        }
    }

    #[inline(never)]
    fn to_r_dollar(&self, cont: &Context) -> (String, Context) {
        let Lang::Operator {
            operator: Op::Dollar(_),
            rhs: e1,
            lhs: e2,
            ..
        } = self
        else {
            unreachable!("to_r_dollar: called on a non-matching expression")
        };
        let e1 = (**e1).clone();
        let e2 = (**e2).clone();
        let t1 = typing(cont, &e1).value;
        let val = match (t1.clone(), e2.clone()) {
            (Type::Vec(vtype, _, _, _), Lang::Variable { name, .. }) if vtype.is_array() => {
                format!("vec_apply(get, {}, typed_vec('{}'))", e1.to_r(cont).0, name)
            }
            (Type::Vec(VecType::S3, _, _, _), Lang::Variable { name, .. }) => {
                let name_str = name.replace("__", ".");
                format!("get({}, '{}')", e1.to_r(cont).0, name_str)
            }
            // A module member (`M::my__v`) or a record field
            // (`r$a__b`): the R name its definition binds.
            (_, Lang::Variable { name, .. }) => format!("{}${}", e1.to_r(cont).0, r_name_symbol(&name)),
            _ => format!("{}${}", e1.to_r(cont).0, e2.to_r(cont).0),
        };
        (val, cont.clone())
    }

    #[inline(never)]
    fn to_r_operator(&self, cont: &Context) -> (String, Context) {
        let Lang::Operator {
            operator: op,
            rhs: e1,
            lhs: e2,
            ..
        } = self
        else {
            unreachable!("to_r_operator: called on a non-matching expression")
        };
        let op_str = format!(" {} ", op);
        Translatable::from(cont.clone()).to_r(e1).add(&op_str).to_r(e2).into()
    }

    #[inline(never)]
    fn to_r_scope(&self, cont: &Context) -> (String, Context) {
        let Lang::Scope { body: exps, .. } = self else {
            unreachable!("to_r_scope: called on a non-matching expression")
        };
        Translatable::from(cont.clone())
            .add("{\n")
            .join(exps, "\n")
            .add("\n}")
            .into()
    }

    #[inline(never)]
    fn to_r_function(&self, cont: &Context) -> (String, Context) {
        let Lang::Function {
            parameters: params,
            body,
            help_data,
            ..
        } = self
        else {
            unreachable!("to_r_function: called on a non-matching expression")
        };
        let fn_type = FunctionType::try_from(typing(cont, self).value.clone())
            .expect("function expression should have a function type");
        let return_type = fn_type.get_return_type();

        // Record alias constructors take specific named fields — calling
        // TypeName(single_value) would fail.  The body already constructs
        // the correct type (via ConstructorCall or List), so skip the
        // output conversion for record aliases.
        let is_record_alias_return = match &return_type {
            // `cont.aliases()` only has aliases explicitly `use`d (or
            // declared) in this module's own scope. A return type can
            // name a record alias that was never imported by name here
            // (only its constructor/functions were), resolved instead
            // through the whole-program `record_aliases` registry — the
            // same fallback `get_matching_alias_signature` relies on.
            Type::Alias(alias_name, _, _, _) => cont
                .aliases()
                .find(|(var, _)| var.get_name() == *alias_name)
                .map(|(_, t)| t.clone())
                .or_else(|| {
                    cont.record_aliases
                        .iter()
                        .find(|(name, _)| name == alias_name)
                        .map(|(_, t)| t.clone())
                })
                .map(|t| matches!(t, Type::Record(_, _)))
                .unwrap_or(false),
            _ => false,
        };
        let annotation = cont.get_type_anotation(&return_type);
        let output_conversion = if is_record_alias_return {
            "".to_string()
        } else if annotation == "identity()" && matches!(reduce_type(cont, &return_type), Type::Vec(..)) {
            // R keeps the class of a scalar operand on a vector of length 1:
            // `xs * 2` would be a `Number` when `xs` has one element.
            match cont.atomic_array_elem(&reduce_type(cont, &return_type)) {
                Some(_) => "erase()".to_string(),
                None => annotation,
            }
        } else if annotation == "identity()" && is_r_block_body(body) {
            // `UseMethod()`, `missing()`, `parent.frame()`… need the frame of the
            // function itself, not the one of a piped argument.
            "".to_string()
        } else {
            annotation
        };

        let has_variadic = params.last().map(|p| p.is_variadic()).unwrap_or(false);
        let list_of_types = params.iter().map(ArgumentType::body_type).collect::<Vec<_>>();
        let sub_context = params
            .iter()
            .map(|arg_typ| arg_typ.clone().set_type(arg_typ.body_type()).to_var(cont))
            .zip(list_of_types.clone())
            .fold(cont.clone(), |context: Context, (var, typ)| {
                context.clone().push_var_type(var, typ, &context)
            });
        let res = if output_conversion.is_empty() {
            "".to_string()
        } else {
            " |> ".to_owned() + &output_conversion
        };
        let body_r = body.to_r(&sub_context).0;
        let with_variadic_collector = if has_variadic {
            let vname = params.last().unwrap().get_argument_str();
            // The body sees the variadic param as `[#N, T]`, so collect
            // the R `...` into a `typed_vec` to match the S3 dispatch the
            // stdlib array functions (`sum`, `map`, `length`, …) rely on.
            let collector = "typed_vec(..., dim = c(...length()))";
            // inject `vname <- typed_vec(...)` after opening `{`
            if let Some(rest) = body_r.strip_prefix('{') {
                format!("{{\n{} <- {}{}", vname, collector, rest)
            } else {
                body_r
            }
        } else {
            body_r
        };
        // --checked (soundness_transpilation.md Phase A): assert each
        // typed param on entry, and the returned value against the
        // declared return type. No-op when checked mode is off.
        let checked_prologue: String = params
            .iter()
            .filter(|p| !p.is_variadic())
            .filter_map(|p| checked_assertions::param_assertion(cont, &p.get_argument_str(), &p.body_type(), help_data))
            .collect();
        let final_body_r = if checked_prologue.is_empty() {
            with_variadic_collector
        } else if let Some(rest) = with_variadic_collector.strip_prefix('{') {
            format!("{{\n{}{}", checked_prologue, rest)
        } else {
            with_variadic_collector
        };
        let final_body_r = checked_assertions::wrap_checked(cont, final_body_r, &return_type, help_data, "return");
        (
            format!(
                "(function({}) {}{}) |> {}",
                params.iter().map(|x| x.to_r(cont)).collect::<Vec<_>>().join(", "),
                final_body_r,
                res,
                cont.get_type_anotation(&fn_type.into())
            ),
            cont.clone(),
        )
    }

    #[inline(never)]
    fn to_r_variable(&self, cont: &Context) -> (String, Context) {
        let Lang::Variable { .. } = self else {
            unreachable!("to_r_variable: called on a non-matching expression")
        };
        //Here we only keep the variable name, the path and the type
        let var = Var::from_language(self.clone()).unwrap();
        // An `@extern`/`@importFrom` function used as a value is the R function itself.
        let r_function = match cont.get_functions_from_name(&var.get_name()).is_empty() {
            true => None,
            false => cont
                .get_extern_r_name(&var.get_name())
                .or_else(|| cont.get_import_from_r_name(&var.get_name())),
        };
        if let Some(r_function) = r_function {
            return (r_function, cont.clone());
        }
        let name = if var.contains("__") {
            var.replace("__", ".").get_name()
        } else {
            var.display_type(cont).get_name()
        };
        (r_symbol(name), cont.clone())
    }

    #[inline(never)]
    fn to_r_function_app(&self, cont: &Context) -> ControlFlow<(String, Context), (String, Context)> {
        let Lang::FunctionApp {
            identifier: exp,
            arguments: vals,
            ..
        } = self
        else {
            unreachable!("to_r_function_app: called on a non-matching expression")
        };
        ControlFlow::Continue({
            // The vector lift decided at type-check time (this node
            // becoming a `Lang::VecFunctionApp`) never survives inside a
            // function body: `function()` returns the original expression
            // and `Lines`/`Scope` typing only rebuilds its last statement,
            // so a lifted call reaches transpilation as a plain
            // FunctionApp again. Re-derive it on the fly — same pattern
            // as the Module arm's PartialApp desugaring — and transpile
            // the lifted node instead (no recursion back here: we only
            // delegate when the variant changed).
            let retyped_typing = typing(cont, self);
            let retyped_value = retyped_typing.value.clone();
            let retyped = retyped_typing.lang;
            if matches!(retyped, Lang::VecFunctionApp { .. }) {
                return ControlFlow::Break(retyped.to_r(cont));
            }
            let var = Var::try_from(exp.clone()).unwrap();
            let arranged = arrange_named_arguments(cont, &var, vals).and_then(Result::ok);
            let vals = arranged.as_ref().map_or(vals, |a| &a.values);

            // `fs(10)` on an array of functions (rfcs/0000-call-array-of-functions.md).
            if cont.get_functions_from_name(&var.get_name()).is_empty() {
                if let Some((_, signature)) = array_of_functions(cont, &var) {
                    let (fs, cont1) = exp.to_r(cont);
                    let args = FunctionType::try_from(signature)
                        .map(|t| t.get_param_types())
                        .unwrap_or_default()
                        .iter()
                        .map(|t| reduce_type(cont, t))
                        .zip(vals.iter())
                        .map(|(t, val)| set_related_type_if_variable((val, &t)))
                        .collect::<Vec<_>>();
                    let (args, cont2) = Translatable::from(cont1).join(&args, ", ").into();
                    let args = if args.is_empty() { args } else { format!(", {}", args) };
                    return ControlFlow::Break((format!("typr_call_each({}{})", fs, args), cont2));
                }
            }

            let (exp_str, cont1) = exp.to_r(cont);
            // Callee may be resolved purely structurally (e.g. an interface
            // method called as a plain function on a rigid-generic/interface
            // receiver, §5 elimination — `try_constrained_variable_match` in
            // function_application.rs), with no directly registered
            // `(name, FunctionType)` entry to look up here. The R call is
            // still just `name(args...)`: S3 dispatch on the first argument
            // resolves the concrete implementation at runtime, wherever it's
            // defined. In that case skip the param-type reduction/annotation
            // below (it only matters for annotating a variable *argument*
            // that is itself an overloaded top-level function reference) and
            // pass the arguments through unchanged.
            let fn_t_opt = cont1
                .get_type_from_variable(&var)
                .ok()
                .and_then(|t| FunctionType::try_from(t).ok())
                .map(|ft| ft.adjust_nb_parameters(vals.len()));
            let new_vals = match &fn_t_opt {
                Some(fn_t) => {
                    let new_args = fn_t
                        .get_param_types()
                        .iter()
                        .map(|arg| reduce_type(&cont1, arg))
                        .collect::<Vec<_>>();
                    vals.iter()
                        .zip(new_args.iter())
                        .map(set_related_type_if_variable)
                        .collect::<Vec<_>>()
                }
                None => vals.clone(),
            };
            let new_vals = match &fn_t_opt {
                Some(fn_t) => name_function_arguments(&cont1, vals, new_vals, &fn_t.get_param_types()),
                None => new_vals,
            };
            // A parameter left out keeps the default of its definition; the ones
            // after it are then passed by name.
            let first_is_given = arranged.as_ref().is_none_or(|a| a.given[0].1);
            let new_vals = match &arranged {
                Some(a) => {
                    let gap = a.given.iter().position(|(_, given)| !given).unwrap_or(a.given.len());
                    new_vals
                        .into_iter()
                        .zip(a.given.iter())
                        .enumerate()
                        .filter(|(_, (_, (_, given)))| *given)
                        .map(|(i, (value, (name, _)))| match i < gap {
                            true => value,
                            false => Lang::KeyValue {
                                key: name.clone(),
                                help_data: value.get_help_data(),
                                value: Box::new(value),
                            },
                        })
                        .collect()
                }
                None => new_vals,
            };
            let cont1_fallback = cont1.clone();
            Var::from_language(*exp.clone())
                .map(|var| {
                    let name = var.get_name();
                    let new_name = if &name[0..1] == "%" {
                        format!("`{}`", name.replace("__", "."))
                    } else {
                        name.replace("__", ".")
                    };
                    if cont1.is_extern_fn(&name) {
                        let r_name = cont1.get_extern_r_name(&name).unwrap_or_else(|| new_name.clone());
                        let return_type = fn_t_opt
                            .as_ref()
                            .map(|ft| ft.get_return_type())
                            .expect("extern function application identifier should have a function type");
                        let lift_fn = extern_lift_fn(&return_type);
                        let declared = fn_t_opt.as_ref().map(|ft| ft.get_param_types()).unwrap_or_default();
                        let (args_vec, current_cont): (Vec<String>, Context) = vals
                            .iter()
                            .zip(new_vals.iter())
                            .enumerate()
                            .fold((Vec::new(), cont1.clone()), |(mut v, c), (i, (orig, val))| {
                                let (s, c2) = native_argument(orig, val, declared.get(i), true, &c);
                                v.push(s);
                                (v, c2)
                            });
                        let args = args_vec.join(", ");
                        let call = format!("{}({})", r_name, args);
                        let result = match lift_fn {
                            Some(f) => format!("{}({})", f, call),
                            None => retag_native_result(call, &return_type, &retyped_value, &current_cont),
                        };
                        (result, current_cont)
                    } else if cont1.is_import_from_fn(&name) {
                        let r_name = cont1.get_import_from_r_name(&name).unwrap_or_else(|| new_name.clone());
                        let declared = fn_t_opt.as_ref().map(|ft| ft.get_param_types()).unwrap_or_default();
                        let (args_vec, current_cont): (Vec<String>, Context) = vals
                            .iter()
                            .zip(new_vals.iter())
                            .enumerate()
                            .fold((Vec::new(), cont1.clone()), |(mut v, c), (i, (orig, val))| {
                                let (s, c2) = native_argument(orig, val, declared.get(i), false, &c);
                                v.push(s);
                                (v, c2)
                            });
                        let call = format!("{}({})", r_name, args_vec.join(", "));
                        let result = match fn_t_opt.as_ref() {
                            Some(ft) => retag_native_result(call, &ft.get_return_type(), &retyped_value, &current_cont),
                            None => call,
                        };
                        (result, current_cont)
                    } else {
                        // `name<Type>(...)` (turbofish-style forced dispatch):
                        // the callee's `related_type` is only ever non-Empty
                        // here when the user wrote an explicit `<Type>`
                        // annotation on this identifier (never set by
                        // unification or argument-position inference, which
                        // only ever touch `vals`/`new_vals`, not `exp`
                        // itself) — so it's always safe to bind straight to
                        // the concrete S3 method, skipping `UseMethod` at
                        // runtime. `Any` maps to `.default`, mirroring the
                        // definition-site precedent (`Lang::Let` arm above)
                        // rather than relying on `get_class`, which
                        // deliberately leaves `Any` unsuffixed.
                        let forced_name = match var.get_type() {
                            Type::Empty(_) => new_name.clone(),
                            Type::Any(_) => format!("{}.default", new_name),
                            ty => format!("{}.{}", new_name, cont1.get_class_unquoted(&ty)),
                        };
                        let cast = (first_is_given && matches!(var.get_type(), Type::Empty(_)))
                            .then(|| dispatch_cast(&var, vals, &cont1))
                            .flatten();
                        let forced_name = chosen_definition(&cont1, &var, vals).unwrap_or(forced_name);
                        let (args, current_cont) = match cast {
                            Some(cast) => {
                                let (first, cont2) = new_vals[0].to_r(&cont1);
                                let first = match new_vals[0] {
                                    Lang::Lambda { .. } => format!("({first})"),
                                    _ => first,
                                };
                                let (rest, cont3): (String, Context) =
                                    Translatable::from(cont2).join(&new_vals[1..], ", ").into();
                                let separator = if rest.is_empty() { "" } else { ", " };
                                (format!("{first} |> {cast}{separator}{rest}"), cont3)
                            }
                            None => Translatable::from(cont1).join(&new_vals, ", ").into(),
                        };
                        (format!("{}({})", r_symbol(forced_name), args), current_cont)
                    }
                })
                .unwrap_or_else(|| {
                    let (args, current_cont) = Translatable::from(cont1_fallback).join(&new_vals, ", ").into();
                    (format!("{}({})", exp_str, args), current_cont)
                })
        })
    }

    #[inline(never)]
    fn to_r_vec_function_app(&self, cont: &Context) -> (String, Context) {
        let Lang::VecFunctionApp {
            vector_type,
            identifier: exp,
            arguments: vals,
            ..
        } = self
        else {
            unreachable!("to_r_vec_function_app: called on a non-matching expression")
        };
        let var = Var::try_from(exp.clone()).unwrap();
        let name = var.get_name();
        let chosen = chosen_definition(cont, &var, vals);
        let str_vals = vals.iter().map(|x| x.to_r(cont).0).collect::<Vec<_>>().join(", ");
        // Step ③ (unification_arrays.md): primitive-element arrays
        // share the bare-atomic-vector representation with `Vec`, so
        // a lifted call over them takes the same vapply/direct-call
        // path. `vec_apply` (the list-based lift) only remains for
        // composite-element (typed_vec) arrays.
        let has_atomic_array_arg = vals
            .iter()
            .any(|val| cont.atomic_array_elem(&val.typing(cont).value).is_some());
        if *vector_type == VecType::Vector || has_atomic_array_arg {
            // `Vec[N, T]` values transpile to plain R atomic vectors (see
            // vectors.md). Base-R/stdlib callees (no user declaration in
            // scope — NB `is_an_untyped_function` returns *false* for
            // them) keep the plain call: their R implementations are
            // natively vectorized. A user-declared scalar function must
            // NOT be called directly though: any `if`/`match` in its
            // transpiled body is scalar-only (`if` on a length > 1
            // condition is a fatal R error since 4.2), even when the
            // type-checker vector-lifted the call. The element-wise lift
            // is made explicit with a `vapply` whose `FUN.VALUE` comes
            // from the callee's static scalar return type (composite or
            // unresolved return → `lapply`). Exception (step 2 of the
            // vector/array unification plan): a user function whose
            // body was proven element-wise at declaration time
            // (`Context::is_vectorizable_fn`, computed by
            // `type_checking::vectorizability`) is called directly —
            // R runs the body once over the whole vector at native
            // speed, with identical element-wise semantics.
            if cont.is_an_untyped_function(&name)
                && !cont.is_vectorizable_fn(&name)
                && !crate::processes::type_checking::vectorizability::is_natively_vectorized_callee(&name)
            {
                let (_, cont1) = exp.to_r(cont);
                let fn_t_opt = cont1
                    .get_type_from_variable(&var)
                    .ok()
                    .and_then(|t| FunctionType::try_from(t).ok());
                let new_vals = match &fn_t_opt {
                    Some(fn_t) => {
                        let new_args = fn_t
                            .get_param_types()
                            .iter()
                            .map(|arg| reduce_type(&cont1, arg))
                            .collect::<Vec<_>>();
                        vals.iter()
                            .zip(new_args.iter())
                            .map(set_related_type_if_variable)
                            .collect::<Vec<_>>()
                    }
                    None => vals.clone(),
                };
                let (arg_strs, current_cont) = new_vals.iter().fold(
                    (Vec::new(), cont1.clone()),
                    |(mut acc, c): (Vec<String>, Context), val| {
                        let (s, c2) = val.to_r(&c);
                        acc.push(s);
                        (acc, c2)
                    },
                );
                // The lift calls the function on one element at a time.
                let dotted = chosen.clone().unwrap_or_else(|| name.replace("__", "."));
                let new_name = if &dotted[0..1] == "%" {
                    format!("`{}`", dotted)
                } else {
                    r_symbol(dotted)
                };
                // Which argument positions actually carry the vector
                // being mapped over (the others are passed through as
                // scalar constants).
                let vec_positions: Vec<usize> = new_vals
                    .iter()
                    .enumerate()
                    .filter(|(_, val)| {
                        let t = reduce_type(&cont1, &val.typing(&cont1).value);
                        matches!(&t, Type::Vec(vt, _, _, _) if vt.is_vector()) || cont1.atomic_array_elem(&t).is_some()
                    })
                    .map(|(i, _)| i)
                    .collect();
                let fun_value = fn_t_opt
                    .as_ref()
                    .map(|fn_t| reduce_type(&cont1, &fn_t.get_return_type()))
                    .and_then(|ret| match ret {
                        Type::Boolean(_, _) => Some("logical(1)"),
                        Type::Integer(_, _) => Some("integer(1)"),
                        Type::Number(_, _) => Some("numeric(1)"),
                        Type::Char(_, _) => Some("character(1)"),
                        _ => None,
                    });
                let code = match vec_positions.as_slice() {
                    [] => format!("{}({})", new_name, arg_strs.join(", ")),
                    [i] => {
                        let inner_args = arg_strs
                            .iter()
                            .enumerate()
                            .map(|(j, s)| if j == *i { ".typr_x".to_string() } else { s.clone() })
                            .collect::<Vec<_>>()
                            .join(", ");
                        let fun = format!("function(.typr_x) {}({})", new_name, inner_args);
                        match fun_value {
                            Some(fv) => format!("vapply({}, {}, {}, USE.NAMES = FALSE)", arg_strs[*i], fun, fv),
                            None => format!("lapply({}, {})", arg_strs[*i], fun),
                        }
                    }
                    many => {
                        let first = &arg_strs[many[0]];
                        let inner_args = arg_strs
                            .iter()
                            .enumerate()
                            .map(|(j, s)| {
                                if many.contains(&j) {
                                    format!("{}[[.typr_i]]", s)
                                } else {
                                    s.clone()
                                }
                            })
                            .collect::<Vec<_>>()
                            .join(", ");
                        let fun = format!("function(.typr_i) {}({})", new_name, inner_args);
                        match fun_value {
                            Some(fv) => {
                                format!("vapply(seq_along({}), {}, {}, USE.NAMES = FALSE)", first, fun, fv)
                            }
                            None => format!("lapply(seq_along({}), {})", first, fun),
                        }
                    }
                };
                (code, current_cont)
            } else {
                let (exp_str, cont1) = exp.to_r(cont);
                // See the comment on the analogous fallback in
                // `Lang::FunctionApp` above: a structurally-resolved
                // (interface/generic-dispatched) callee has no
                // registered signature to look up here.
                let new_vals = match cont1
                    .get_type_from_variable(&var)
                    .ok()
                    .and_then(|t| FunctionType::try_from(t).ok())
                {
                    Some(fn_t) => {
                        let new_args = fn_t
                            .get_param_types()
                            .iter()
                            .map(|arg| reduce_type(&cont1, arg))
                            .collect::<Vec<_>>();
                        vals.iter()
                            .zip(new_args.iter())
                            .map(set_related_type_if_variable)
                            .collect::<Vec<_>>()
                    }
                    None => vals.clone(),
                };
                let (args, current_cont) = Translatable::from(cont1).join(&new_vals, ", ").into();
                Var::from_language(*exp.clone())
                    .map(|var| {
                        let name = var.get_name();
                        let new_name = if let Some(chosen) = &chosen {
                            r_symbol(chosen.clone())
                        } else if &name[0..1] == "%" {
                            format!("`{}`", name.replace("__", "."))
                        } else {
                            r_symbol(name.replace("__", "."))
                        };
                        (format!("{}({})", new_name, args), current_cont.clone())
                    })
                    .unwrap_or((format!("{}({})", exp_str, args), current_cont))
            }
        } else if name == "reduce" {
            (format!("vec_reduce({})", str_vals), cont.clone())
        } else if name == "extend" {
            (format!("vec_extend({})", str_vals), cont.clone())
        } else if cont.is_an_untyped_function(&name) {
            let name = name.replace("__", ".");
            let new_name = if &name[0..1] == "%" {
                format!("`{}`", name)
            } else {
                name.to_string()
            };
            let s = format!("vec_apply({}, {})", new_name, str_vals);
            (s, cont.clone())
        } else {
            let (exp_str, cont1) = exp.to_r(cont);
            // See the comment on the analogous fallback in
            // `Lang::FunctionApp` above.
            let new_vals = match cont1
                .get_type_from_variable(&var)
                .ok()
                .and_then(|t| FunctionType::try_from(t).ok())
            {
                Some(fn_t) => {
                    let new_args = fn_t
                        .get_param_types()
                        .iter()
                        .map(|arg| reduce_type(&cont1, arg))
                        .collect::<Vec<_>>();
                    vals.iter()
                        .zip(new_args.iter())
                        .map(set_related_type_if_variable)
                        .collect::<Vec<_>>()
                }
                None => vals.clone(),
            };
            let (args, current_cont) = Translatable::from(cont1).join(&new_vals, ", ").into();
            Var::from_language(*exp.clone())
                .map(|var| {
                    let name = var.get_name();
                    let new_name = if &name[0..1] == "%" {
                        format!("`{}`", name.replace("__", "."))
                    } else {
                        r_symbol(name.replace("__", "."))
                    };
                    (format!("vec_apply({}, {})", new_name, args), current_cont.clone())
                })
                .unwrap_or((format!("vec_apply({}, {})", exp_str, args), current_cont))
        }
    }

    #[inline(never)]
    fn to_r_array_indexing(&self, cont: &Context) -> (String, Context) {
        let Lang::ArrayIndexing {
            identifier: exp,
            indexing: val,
            ..
        } = self
        else {
            unreachable!("to_r_array_indexing: called on a non-matching expression")
        };
        let receiver_type = typing(cont, exp).value;
        let Some(index) = Index::of(val) else {
            unreachable!("to_r_array_indexing: an index is always a list of members")
        };
        // A record or data frame: the same R as `x$name`, which no method of
        // `[[` can intercept.
        if let Some(field) = indexing::as_field(cont, exp, &receiver_type, &index) {
            return field.to_r(cont);
        }
        let (exp_str, _) = exp.to_r(cont);
        // `f(x) |> g()[[1]]` would index the last call only.
        let simple = matches!(
            &**exp,
            Lang::Variable { .. } | Lang::Operator { .. } | Lang::ArrayIndexing { .. } | Lang::Scope { .. }
        );
        let exp_str = if simple { exp_str } else { format!("({exp_str})") };
        let members: Vec<String> = index.members.iter().map(|m| m.to_simple_r(cont).0).collect();
        if let Some(operator) = indexing::user_operator(cont, &receiver_type, &index) {
            let members = members.join(", ");
            let res = match operator {
                indexing::SELECTION => format!("{exp_str}[{members}]"),
                _ => format!("{exp_str}[[{members}]]"),
            };
            return (res, cont.clone());
        }
        let is_array = matches!(reduce_type(cont, &receiver_type), Type::Vec(..) | Type::Refined(..));
        // `v[-i]` counts from the end: `v[[length(v) + 1L - i]]`.
        let from_the_end = match index.members.as_slice() {
            [Lang::Integer { value, .. }] if *value == -1 => Some(String::new()),
            [Lang::Integer { value, .. }] if *value < 0 => Some(format!(" - {}L", -value - 1)),
            [Lang::Neg { value, .. }] if matches!(reduce_type(cont, &typing(cont, value).value), Type::Integer(..)) => {
                Some(format!(" + 1L - {}", value.to_r(cont).0))
            }
            _ => None,
        };
        let res = match (from_the_end, members.as_slice()) {
            (Some(offset), _) if simple => format!("{exp_str}[[length({exp_str}){offset}]]"),
            // The array is computed once.
            (Some(offset), _) => format!("(function(x) x[[length(x){offset}]])({exp_str})"),
            // `v[1:3]` / `v[mask]` select a sub-vector: single bracket
            // (`v[[1:3]]` would index recursively in R).
            (None, [member]) if is_array && !index.double && index.is_vector(cont) => {
                format!("{exp_str}[{member}]")
            }
            // An array of arrays is not an R matrix: one `[[` per dimension.
            (None, members) if is_array => members.iter().fold(exp_str, |place, m| format!("{place}[[{m}]]")),
            (None, members) => format!("{exp_str}[[{}]]", members.join(", ")),
        };
        (res, cont.clone())
    }

    #[inline(never)]
    fn to_r_let(&self, cont: &Context) -> (String, Context) {
        let Lang::Let {
            variable: expr,
            r#type: ttype,
            expression: body,
            is_public,
            is_testable: _,
            is_export,
            help_data,
        } = self
        else {
            unreachable!("to_r_let: called on a non-matching expression")
        };
        let (body_str, new_cont) = body.to_r(cont);
        // --checked (soundness_transpilation.md Phase A): only
        // annotated `let x: T <- expr` are instrumented, matching the
        // plan's v1 boundary table — un-annotated lets and function
        // definitions (which have no `let`-level type annotation)
        // stay untouched here (functions get their own check via the
        // `Lang::Function` return-type wrap).
        let body_str = if ttype.is_empty() {
            body_str
        } else {
            let what = format!("let {}", Var::try_from(expr).map(|v| v.get_name()).unwrap_or_default());
            checked_assertions::wrap_checked(&new_cont, body_str, ttype, help_data, &what)
        };
        // The definition's own R name when `name.Suffix` is taken by another.
        let unique_name = Var::try_from(expr)
            .ok()
            .and_then(|v| definitions::unique_name_at(cont, &v.get_name(), &v.get_help_data()));
        let new_name = match &unique_name {
            Some(name) => format_backtick(name.clone()),
            None => format_backtick(expr.clone().to_r(cont).0),
        };

        // `vec_cast__hms__character` is a whole S3 method name: no class is
        // appended to it, so none can be split off.
        let is_written_method = Var::try_from(expr).is_ok_and(|v| v.get_name().contains("__"));
        // A public function is exported, and so is every S3 method it is emitted
        // as: an exported generic without its methods cannot be called from
        // outside the package.
        let is_function = Function::try_from((**body).clone()).is_ok();
        let is_exported = *is_export
            || (*is_public && is_function && unique_name.is_none() && cont.get_environment() == Environment::Project);
        let method_export = if is_exported && cont.get_environment() == Environment::Project {
            "#' @export\n"
        } else {
            ""
        };

        let (r_code, _new_name2) = Function::try_from((**body).clone())
            .map(|func| {
                let arity_zero = func.get_arg_types().is_empty();
                let related_type = Var::try_from(expr)
                    .ok()
                    .map(|v| v.get_type())
                    .filter(|t| !matches!(t, Type::Empty(_) | Type::UnknownFunction(_)))
                    .unwrap_or_else(|| typing(cont, expr).value);
                // `Lovable@A` dispatches as its bound `Lovable`.
                let related_type = match related_type {
                    Type::Bounded(_, bound, _) => *bound,
                    other => other,
                };
                let method = match cont.get_environment() {
                    // `generic.Class` → `@method generic Class`. Only the
                    // class suffix is split off: the generic itself may
                    // hold dots (`.helper`, `as__x` → `as.x`).
                    // A zero-parameter function has no argument to dispatch
                    // on, so it is a plain module function, not an S3 method.
                    // roxygen2 also rejects `@method` with fewer than two
                    // words, so the tag is only emitted when both a generic
                    // and a class are known.
                    // A longer name is no S3 method of anything.
                    Environment::Project if arity_zero || unique_name.is_some() => "".to_string(),
                    Environment::Project => {
                        let bare = new_name.replace("`", "");
                        let suffix = cont.get_class_unquoted(&related_type);
                        match bare.strip_suffix(&format!(".{}", suffix)) {
                            Some(generic) if !generic.is_empty() && !is_written_method => {
                                format!("#' @method {} {}\n", generic, suffix)
                            }
                            _ => {
                                let words = bare.replace(".", " ");
                                // roxygen2 takes two words; it finds the
                                // generic of a longer name by itself.
                                if words.split_whitespace().count() == 2 {
                                    format!("#' @method {}\n", words)
                                } else {
                                    "".to_string()
                                }
                            }
                        }
                    }
                    _ => "".to_string(),
                };
                match related_type {
                    Type::Empty(_) => (format!("{} <- {}", new_name, body_str), new_name.clone()),
                    // `Type::Any` is the one case `display_type` (which produced
                    // `new_name` above) deliberately leaves unsuffixed — see its
                    // own `Type::Empty(_) | Type::Any(_) => ""` arm — so `.default`
                    // must be appended explicitly here. Bare/kinded generics
                    // (`Type::Generic`, `Type::KindedGen`) are NOT special-cased:
                    // `display_type` already resolved them to `name.default` via
                    // `get_class`'s "default" fallback, so they fall through to
                    // the catch-all `_` arm below and use `new_name` as-is.
                    //
                    // `.default` only makes sense behind a `UseMethod` stub, and
                    // `get_all_generic_functions` never emits one for a
                    // function whose first parameter is `Any`. When no other
                    // overload of this name gets a stub, `ff.default` would be
                    // unreachable (`ff` not found at run time, case 0157), so
                    // the function is defined under its plain name instead.
                    Type::Any(_) if !cont.has_dispatch_stub(new_name.trim_matches('`')) => {
                        (format!("{} <- {}", new_name, body_str), new_name.clone())
                    }
                    Type::Any(_) => (
                        format!(
                            "{} <- {}",
                            format_backtick(format!("{}.default", new_name.trim_matches('`'))),
                            body_str
                        ),
                        new_name.clone(),
                    ),
                    _ => {
                        let mut code = format!("{}{} <- {}", method, new_name, body_str);
                        // Interfaces are satisfied structurally at compile
                        // time, but R dispatches nominally on the runtime
                        // class vector. Constructed records carry the
                        // interface class (see the record-alias arm), but
                        // primitives (`integer`, `character`, …) and values
                        // built outside TypR constructors never do — so a
                        // method whose dispatch parameter is a *pure*
                        // interface (interface facet, no record facet) also
                        // registers itself as the `.default` fallback.
                        // `UseMethod` only reaches `.default` when no more
                        // specific method matches, so this never overrides
                        // a concrete-type method.
                        //
                        // Same reasoning for a `Foreign<T>`-family dispatch
                        // parameter (soundness_transpilation.md Phase D):
                        // the emitted method's suffix is the TypR-side
                        // alias's own (possibly monomorphized) name (e.g.
                        // `Foreign0`), but a real foreign value's runtime
                        // class is whatever R/S4/R6/… gave it (`lm`,
                        // `Matrix`, a user S4 class, …) — never that
                        // synthetic name — so a plain `name.Foreign0`
                        // method is dead code no call can ever reach
                        // without this `.default` fallback.
                        let suffix = cont.get_class_unquoted(&related_type);
                        let is_foreign_dispatch =
                            matches!(&related_type, Type::Alias(name, _, _, _) if cont.resolves_to_foreign_alias(name));
                        if suffix != "default"
                            && unique_name.is_none()
                            && !is_written_method
                            && (is_foreign_dispatch
                                || (facets::interface_facet(cont, &related_type).is_some()
                                    && facets::record_facet(cont, &related_type).is_none()))
                        {
                            // `new_name` may be backtick-wrapped (dotted
                            // method names always are) — strip them before
                            // splitting off the suffix, re-wrap on emit.
                            if let Some(base) = new_name.trim_matches('`').strip_suffix(&format!(".{}", suffix)) {
                                let default_method = match cont.get_environment() {
                                    Environment::Project => {
                                        format!("{}#' @method {} default\n", method_export, base)
                                    }
                                    _ => "".to_string(),
                                };
                                code = format!(
                                    "{}\n{}{} <- {}",
                                    code,
                                    default_method,
                                    format_backtick(format!("{}.default", base)),
                                    new_name
                                );
                            }
                        }
                        if unique_name.is_none() && !is_written_method {
                            let bare = new_name.trim_matches('`');
                            if let Some(base) = bare.strip_suffix(&format!(".{}", suffix)) {
                                for class in bare_member_classes(&related_type, cont) {
                                    if class == suffix || definitions::has_method(cont, base, class) {
                                        continue;
                                    }
                                    let tag = match cont.get_environment() {
                                        Environment::Project => {
                                            format!("{}#' @method {} {}\n", method_export, base, class)
                                        }
                                        _ => "".to_string(),
                                    };
                                    code = format!("{}\n{}`{}.{}` <- {}", code, tag, base, class, new_name);
                                }
                            }
                        }
                        (code, new_name.clone())
                    }
                }
            })
            .unwrap_or((format!("{} <- {}", new_name, body_str), new_name));
        let code = if !ttype.is_empty() {
            let type_annotation = new_cont.get_type_anotation(ttype);
            // `as! T` already applies it.
            let already_applied = matches!(body.as_ref(), Lang::ValidatingCast { literal_type: None, type_name, .. }
                if cast_label(type_name, cont).as_ref() == Some(&type_annotation));
            if already_applied {
                format!("{}\n", r_code)
            } else {
                format!("{} |> {}\n", r_code, type_annotation)
            }
        } else {
            r_code + "\n"
        };
        // RFC-TR-032: @export prepends `#' @export` for R package API
        let code = if is_exported {
            format!("#' @export\n{}", code)
        } else {
            code
        };
        (code, new_cont)
    }

    #[inline(never)]
    fn to_r_array(&self, cont: &Context) -> (String, Context) {
        let Lang::Array { .. } = self else {
            unreachable!("to_r_array: called on a non-matching expression")
        };
        let typ = self.typing(cont).value;
        let array = array_literal_raw(self, cont);
        (
            format!("{} |> {}", array, cont.get_type_anotation(&typ)),
            cont.to_owned(),
        )
    }

    #[inline(never)]
    fn to_r_record_literal(&self, cont: &Context) -> ControlFlow<(String, Context), (String, Context)> {
        let Lang::List { value: args, .. } = self else {
            unreachable!("to_r_record_literal: called on a non-matching expression")
        };
        ControlFlow::Continue({
            let (body, current_cont) = Translatable::from(cont.clone()).join_arg_val(args, ",\n ").into();
            let (typ, _, _) = typing(cont, self).to_tuple();
            // For record-alias types use the constructor directly
            if let Type::Alias(alias_name, _, _, _) = &typ {
                let is_record = cont
                    .aliases()
                    .find(|(var, _)| var.get_name() == *alias_name)
                    .map(|(_, t)| matches!(t, Type::Record(_, _)))
                    .unwrap_or(false);
                if is_record {
                    return ControlFlow::Break((format!("{}({})", alias_name, body), current_cont));
                }
            }
            let anotation = cont.get_type_anotation(&typ);
            cont.get_classes(&typ)
                .map(|_| format!("list({}) |> {}", body, anotation))
                .unwrap_or(format!("list({}) |> {}", body, anotation))
                .to_some()
                .map(|s| (s, current_cont))
                .unwrap()
        })
    }

    #[inline(never)]
    fn to_r_record_spread(&self, cont: &Context) -> ControlFlow<(String, Context), (String, Context)> {
        let Lang::List {
            value: args, spreads, ..
        } = self
        else {
            unreachable!("to_r_record_spread: called on a non-matching expression")
        };
        ControlFlow::Continue({
            let mut spreads_iter = spreads.iter();
            let first = spreads_iter.next().expect("checked non-empty above");
            let (mut base, mut current_cont) = first.to_r(cont);
            for spread_expr in spreads_iter {
                let (next, next_cont) = spread_expr.to_r(&current_cont);
                base = format!("spread({}, {})", base, next);
                current_cont = next_cont;
            }
            if args.is_empty() {
                return ControlFlow::Break((base, current_cont));
            }
            let (overrides, current_cont) = Translatable::from(current_cont).join_arg_val(args, ", ").into();
            (format!("spread({}, list({}))", base, overrides), current_cont)
        })
    }

    #[inline(never)]
    fn to_r_data_frame(&self, cont: &Context) -> (String, Context) {
        let Lang::DataFrame { value: args, .. } = self else {
            unreachable!("to_r_data_frame: called on a non-matching expression")
        };
        let (body, current_cont) = Translatable::from(cont.clone()).join_arg_val(args, ",\n ").into();
        let (typ, _, _) = typing(cont, self).to_tuple();
        let anotation = cont.get_type_anotation(&typ);
        cont.get_classes(&typ)
            .map(|_| format!("data.frame({}) |> {}", body, anotation))
            .unwrap_or(format!("data.frame({}) |> {}", body, anotation))
            .to_some()
            .map(|s| (s, current_cont))
            .unwrap()
    }

    #[inline(never)]
    fn to_r_if_without_else(&self, cont: &Context) -> (String, Context) {
        let Lang::If {
            condition: cond,
            if_block: exp,
            ..
        } = self
        else {
            unreachable!("to_r_if_without_else: called on a non-matching expression")
        };
        Translatable::from(cont.clone())
            .add("if(")
            .to_r(cond)
            .add(") {\n")
            .to_r(exp)
            .add(" \n}")
            .into()
    }

    #[inline(never)]
    fn to_r_if(&self, cont: &Context) -> (String, Context) {
        let Lang::If {
            condition: cond,
            if_block: exp,
            else_block: els,
            help_data: _,
        } = self
        else {
            unreachable!("to_r_if: called on a non-matching expression")
        };
        Translatable::from(cont.clone())
            .add("if(")
            .to_r(cond)
            .add(") {\n")
            .to_r(exp)
            .add(" \n} else ")
            .to_r(els)
            .into()
    }

    #[inline(never)]
    fn to_r_tuple(&self, cont: &Context) -> (String, Context) {
        let Lang::Tuple { value: vals, .. } = self else {
            unreachable!("to_r_tuple: called on a non-matching expression")
        };
        // Attach the registered TupleN alias class on top of the bare
        // 'Tuple' marker — S3 methods on tuple-typed parameters are
        // emitted as `name.TupleN`, so the runtime value must carry
        // that class for UseMethod dispatch to find them.
        let typ = self.typing(cont).value;
        let (body, current_cont): (String, Context) = Translatable::from(cont.clone())
            .add("struct(list(")
            .join(vals, ", ")
            .add("), 'Tuple')")
            .into();
        (format!("{} |> {}", body, cont.get_type_anotation(&typ)), current_cont)
    }

    #[inline(never)]
    fn to_r_assign(&self, cont: &Context) -> (String, Context) {
        let Lang::Assign {
            identifier: var,
            expression: exp,
            ..
        } = self
        else {
            unreachable!("to_r_assign: called on a non-matching expression")
        };
        if let Some(indexing::Write::As(assign) | indexing::Write::Element(assign)) = indexing::write(cont, var, exp) {
            return assign.to_r(cont);
        }
        Translatable::from(cont.clone()).to_r(var).add(" <- ").to_r(exp).into()
    }

    #[inline(never)]
    fn to_r_tag(&self, cont: &Context) -> (String, Context) {
        let Lang::Tag { name: s, value: t, .. } = self else {
            unreachable!("to_r_tag: called on a non-matching expression")
        };
        let (t_str, new_cont) = t.to_r(cont);
        let is_empty = matches!(t.as_ref(), Lang::Empty(_));
        // Canonical representation (see validation_variant_d_union.md §2):
        // tag identity in position 1, payload under `body`, class enriched
        // with the union name (when the tag belongs to a declared union)
        // plus `Tag`/`list`. This makes the literal interchangeable with
        // the value produced by the variant constructor `V(...)`, so
        // `match` and the variant validators apply to both origins.
        let class = match find_union_for_tag(s, cont) {
            Some(union_name) => format!("c('{}', '{}', 'Tag', 'list')", s, union_name),
            None => format!("c('{}', 'Tag', 'list')", s),
        };
        let value = if is_empty {
            format!("structure(list('{}'), class = {})", s, class)
        } else {
            format!("structure(list('{}', body = {}), class = {})", s, t_str, class)
        };
        (value, new_cont)
    }

    #[inline(never)]
    fn to_r_return(&self, cont: &Context) -> (String, Context) {
        let Lang::Return { value: exp, .. } = self else {
            unreachable!("to_r_return: called on a non-matching expression")
        };
        Translatable::from(cont.clone())
            .add("return(")
            .to_r(exp)
            .add(")")
            .into()
    }

    #[inline(never)]
    fn to_r_lambda(&self, cont: &Context) -> (String, Context) {
        let Lang::Lambda {
            parameters: params,
            body: bloc,
            ..
        } = self
        else {
            unreachable!("to_r_lambda: called on a non-matching expression")
        };
        let param_names: Vec<String> = params
            .iter()
            .map(|p: &Lang| match p {
                Lang::Variable { name, .. } => name.clone(),
                _ => "x".to_string(),
            })
            .collect();
        (
            format!("function({}) {{ {} }}", param_names.join(", "), bloc.to_r(cont).0),
            cont.clone(),
        )
    }

    #[inline(never)]
    fn to_r_match(&self, cont: &Context) -> (String, Context) {
        let Lang::Match {
            target: exp, branches, ..
        } = self
        else {
            unreachable!("to_r_match: called on a non-matching expression")
        };
        (
            to_pattern_match_statement((**exp).clone(), branches, cont),
            cont.clone(),
        )
    }

    #[inline(never)]
    fn to_r_for_loop(&self, cont: &Context) -> (String, Context) {
        let Lang::ForLoop {
            identifier: var,
            expression: iterator,
            body,
            ..
        } = self
        else {
            unreachable!("to_r_for_loop: called on a non-matching expression")
        };
        Translatable::from(cont.clone())
            .add("for (")
            .to_r_safe(var)
            .add(" in ")
            .to_r_safe(iterator)
            .add(") {\n")
            .to_r_safe(body)
            .add("\n}")
            .into()
    }

    #[inline(never)]
    fn to_r_r_function(&self, cont: &Context) -> (String, Context) {
        let Lang::RFunction {
            parameters: vars, body, ..
        } = self
        else {
            unreachable!("to_r_r_function: called on a non-matching expression")
        };
        Translatable::from(cont.clone())
            .add("function (")
            .join(vars, ", ")
            .add(") \n")
            .add(body)
            .add("\n")
            .into()
    }

    #[inline(never)]
    fn to_r_extern_block(&self, cont: &Context) -> (String, Context) {
        let Lang::ExternBlock {
            parameters: params,
            body,
            ..
        } = self
        else {
            unreachable!("to_r_extern_block: called on a non-matching expression")
        };
        let param_names = params.iter().map(|p| p.to_r(cont)).collect::<Vec<_>>().join(", ");
        (format!("function({}) {{\n{}\n}}", param_names, body), cont.clone())
    }

    #[inline(never)]
    fn to_r_alias(&self, cont: &Context) -> (String, Context) {
        let Lang::Alias {
            identifier: ident,
            target_type: typ,
            is_export,
            help_data,
            ..
        } = self
        else {
            unreachable!("to_r_alias: called on a non-matching expression")
        };
        let name = Var::from_language(*ident.clone())
            .map(|v| v.get_name())
            .unwrap_or_default();
        // An intersection alias (`A & B`, `%T & list {...}`, ...) has
        // no fixed runtime shape on any non-record member — TypR
        // doesn't monomorphize generics, R has no class for "any
        // record", and interface members contribute methods, not
        // fields — but every `Record`/list member found anywhere in
        // the intersection does have fields worth constructing and
        // validating. `facets::record_facet` flattens the whole
        // intersection and merges all such members into one field
        // set (see its doc comment for why a simple pairwise
        // `norm_intersection` reduction isn't enough on its own), so
        // substituting that merged record here routes any list-
        // bearing intersection into the existing `Type::Record`
        // pipeline below (constructor/annotator/validator) instead
        // of the unrelated union-alias `Type::Operator` catch-all,
        // which doesn't apply here and previously produced no R code
        // at all for these shapes, leaving `validate_X`/`as.X`
        // referenced elsewhere but never defined.
        let typ_for_dispatch: Type = match typ {
            Type::Operator(TypeOperator::Intersection, _, _, h) => facets::record_facet(cont, typ)
                .map(|fields| Type::Record(fields, h.clone()))
                .unwrap_or_else(|| typ.clone()),
            _ => typ.clone(),
        };
        let (alias_code, alias_cont) = match &typ_for_dispatch {
            Type::Record(fields, _) => {
                let mut sorted_fields: Vec<&ArgumentType> = fields.iter().collect();
                sorted_fields.sort_by_key(|f| f.get_argument_str());
                let params = sorted_fields
                    .iter()
                    .map(|f| r_name_symbol(&f.get_argument_str()))
                    .collect::<Vec<_>>()
                    .join(", ");
                // Each field is only added to `explicit` when the caller
                // actually supplied it (`missing()`, not a NULL default):
                // a record-typed `.spread` (spread_operator3.md) may cover
                // the field instead, and `missing()` never forces the
                // argument promise, so unsupplied fields stay lazy/unevaluated.
                let explicit_lines = sorted_fields
                    .iter()
                    .map(|f| {
                        let n = r_name_string(&f.get_argument_str());
                        let sym = r_name_symbol(&f.get_argument_str());
                        format!("  if (!missing({sym})) explicit[[\"{n}\"]] <- {sym}")
                    })
                    .collect::<Vec<_>>()
                    .join("\n");
                // Constructor: collect the explicitly-supplied fields, merge
                // them over `.spread` (explicit wins, extra spread fields are
                // kept), then delegate entirely to the annotator. It neither
                // adds classes nor validates.
                let constructor = format!(
                    "{name} <- function({params}, .spread = NULL) {{\n  explicit <- list()\n{explicit_lines}\n  x <- typr_spread_record(explicit, .spread)\n  typr_as_{name}(x)\n}}"
                );
                // Structural supertypes: any record alias whose fields are a
                // strict subset of this alias's fields. They are included in
                // the S3 class vector so that methods defined on the supertype
                // dispatch correctly to subtype values.
                //
                // Candidates come from the whole-program `record_aliases`
                // registry, not just `cont.aliases()`: the latter is scoped
                // to the current module body, so a supertype declared in a
                // sibling `mod` file (e.g. `Position` while transpiling
                // `Circle` in another file) would otherwise never be found,
                // even though R's S3 classes have no module privacy.
                // Built as an ordered Vec (not a HashMap) and deduplicated by
                // first occurrence, so candidate order — and therefore the
                // final sort below — stays deterministic across runs.
                let mut seen_names: std::collections::HashSet<String> = std::collections::HashSet::new();
                let candidates: Vec<(String, Type)> = cont
                    .aliases()
                    .map(|(var, typ)| (var.get_name(), typ.clone()))
                    .chain(cont.record_aliases.iter().cloned())
                    .filter(|(other_name, _)| seen_names.insert(other_name.clone()))
                    .collect();
                let mut supertype_entries: Vec<(String, usize)> = candidates
                    .into_iter()
                    .filter_map(|(other_name, typ)| {
                        if other_name == name {
                            return None;
                        }
                        if let Type::Record(other_fields, _) = typ {
                            if fields.is_superset(&other_fields) && other_fields != *fields {
                                Some((other_name, other_fields.len()))
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    })
                    .collect();
                // More-specific supertypes (more fields) first for correct S3
                // dispatch order; ties broken by name for determinism.
                supertype_entries.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
                // Interfaces-as-classes: any named interface alias — or an
                // intersection alias with an interface facet, e.g.
                // `Combined <- list {...} & interface {...}` — that this
                // record structurally satisfies is also added to the class
                // vector, so functions dispatching on the interface name
                // (`describe.Viewable`) apply to values of this type through
                // normal S3 dispatch. Satisfaction is checked against the
                // final whole-program context (transpiling runs after all
                // typing), so implementing functions declared later in the
                // source are already visible here.
                let self_alias = Type::Alias(name.clone(), vec![], false, HelpData::default());
                let mut seen_ifaces: std::collections::HashSet<String> = std::collections::HashSet::new();
                let mut interface_entries: Vec<(String, usize)> = cont
                    .aliases()
                    .filter(|(var, _)| var.get_name() != name)
                    .filter(|(_, alias_typ)| !alias_typ.has_generic())
                    .filter(|(var, _)| cont.is_runtime_interface(&var.get_name()))
                    .filter_map(|(var, alias_typ)| {
                        let methods = facets::interface_facet(cont, alias_typ)?;
                        // An empty interface constrains nothing: no runtime class.
                        if methods.is_empty() {
                            return None;
                        }
                        (seen_ifaces.insert(var.get_name()) && self_alias.is_subtype_raw(alias_typ, cont))
                            .then(|| (var.get_name(), methods.len()))
                    })
                    .collect();
                // More methods = more specific; ties broken by name.
                interface_entries.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(&b.0)));
                // Record supertypes (structural field subsets) first, then
                // interfaces: a record supertype is always at least as
                // specific a match as an interface constraint.
                let all_super_names: Vec<String> = supertype_entries
                    .iter()
                    .chain(interface_entries.iter())
                    .map(|(n, _)| format!("\"{n}\""))
                    .collect();
                let supertype_class_str = if all_super_names.is_empty() {
                    String::new()
                } else {
                    format!(", {}", all_super_names.join(", "))
                };
                // Annotator: the single entry point that adds the class
                // (idempotently), runs the internal validator, then the
                // user validator (`validate` S3 generic, default = identity).
                let annotator = format!(
                    "typr_as_{name} <- function(x) {{\n  if (!inherits(x, \"{name}\")) class(x) <- c(\"{name}\"{supertype_class_str}, \"list\")\n  x <- validate_{name}(x)\n  x <- validate(x)\n  x\n}}{public}", public = cont.public_coercer(&name)
                );
                let fields_quoted = sorted_fields
                    .iter()
                    .map(|f| format!("\"{}\"", r_name_string(&f.get_argument_str())))
                    .collect::<Vec<_>>()
                    .join(", ");
                // Per-field type invariants. Fields whose type has no runtime
                // shape are only checked for presence (above).
                let field_checks_block = validators::field_checks(cont, &name, &sorted_fields, false);
                // Internal validator: pure structural invariants only.
                // It must not reconstruct the value (that would recurse
                // back through the constructor / annotator).
                let validator = format!(
                    "validate_{name} <- function(x) {{\n  required_fields <- c({fields_quoted})\n  missing_fields <- setdiff(required_fields, names(x))\n  if (length(missing_fields) > 0) {{\n    missing <- missing_fields[[1]]\n    message <- paste0(\"Validation failed for type {name}: missing fields: \", paste(missing_fields, collapse = \", \"))\n    typr_fail(\"{name}\", missing, \"missing_field\", missing, \"missing\", message)\n  }}\n{field_checks_block}  x\n}}"
                );
                let coercer = if has_coerce_annotation(help_data) {
                    let coerce_checks = validators::coerce_fields(cont, &name, &sorted_fields);
                    format!("coerce_{name} <- function(x) {{\n{coerce_checks}  typr_as_{name}(x)\n}}\n")
                } else {
                    String::new()
                };
                (
                    format!("{constructor}\n{annotator}\n{validator}\n{coercer}"),
                    cont.clone(),
                )
            }
            // Dataframe alias (`type Df <- dataframe[#N]{ ... }` /
            // `df[3]{ ... }`): same constructor/annotator/validator
            // pipeline as a record alias, but columns are assembled
            // into a `data.frame` instead of a `list`, the class
            // chain carries `"data.frame"`, and a concrete size
            // index (`df[3]{...}`) additionally checks `nrow(x)`.
            Type::Vec(VecType::DataFrame, _, fields_type, _) if matches!(fields_type.as_ref(), Type::Record(_, _)) => {
                use crate::components::r#type::tint::Tint;
                let fields = match fields_type.as_ref() {
                    Type::Record(fields, _) => fields,
                    _ => unreachable!(),
                };
                let mut sorted_fields: Vec<&ArgumentType> = fields.iter().collect();
                sorted_fields.sort_by_key(|f| f.get_argument_str());
                let params = sorted_fields
                    .iter()
                    .map(|f| r_name_symbol(&f.get_argument_str()))
                    .collect::<Vec<_>>()
                    .join(", ");
                let explicit_lines = sorted_fields
                    .iter()
                    .map(|f| {
                        let n = r_name_string(&f.get_argument_str());
                        let sym = r_name_symbol(&f.get_argument_str());
                        format!("  if (!missing({sym})) explicit[[\"{n}\"]] <- {sym}")
                    })
                    .collect::<Vec<_>>()
                    .join("\n");
                // Constructor: collect the explicitly-supplied columns,
                // merge them over `.spread`, assemble into a
                // `data.frame`, then delegate to the annotator.
                let constructor = format!(
                    "{name} <- function({params}, .spread = NULL) {{\n  explicit <- list()\n{explicit_lines}\n  x <- typr_spread_record(explicit, .spread)\n  typr_as_{name}(do.call(data.frame, c(x, list(stringsAsFactors = FALSE))))\n}}"
                );
                // Annotator: adds the class (idempotently), runs the
                // internal validator, then the user validator.
                let annotator = format!(
                    "typr_as_{name} <- function(x) {{\n  if (!inherits(x, \"{name}\")) class(x) <- c(\"{name}\", \"data.frame\", \"list\")\n  x <- validate_{name}(x)\n  x <- validate(x)\n  x\n}}{public}", public = cont.public_coercer(&name)
                );
                let fields_quoted = sorted_fields
                    .iter()
                    .map(|f| format!("\"{}\"", r_name_string(&f.get_argument_str())))
                    .collect::<Vec<_>>()
                    .join(", ");
                // Per-column type invariants.
                let field_checks_block = validators::field_checks(cont, &name, &sorted_fields, true);
                // Row-count check: only emitted when the size index is
                // a concrete literal (`df[3]{...}`); a generic (`#N`)
                // or unconstrained (`df{...}`) size imposes no check.
                let size_check = if let Some(Type::Integer(Tint::Val(n), _)) = typ_for_dispatch.vec_length() {
                    format!(
                        "  if (nrow(x) != {n}) stop(paste0(\"Validation failed for type {name}: expected {n} rows, got \", nrow(x)))\n"
                    )
                } else {
                    String::new()
                };
                let validator = format!(
                    "validate_{name} <- function(x) {{\n  if (!is.data.frame(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"data.frame\", class(x)[1], \"Validation failed for type {name}: expected a data.frame\")\n  required_fields <- c({fields_quoted})\n  missing_fields <- setdiff(required_fields, names(x))\n  if (length(missing_fields) > 0) {{\n    missing <- missing_fields[[1]]\n    message <- paste0(\"Validation failed for type {name}: missing columns: \", paste(missing_fields, collapse = \", \"))\n    typr_fail(\"{name}\", missing, \"missing_field\", missing, \"missing\", message)\n  }}\n{field_checks_block}{size_check}  x\n}}"
                );
                (format!("{constructor}\n{annotator}\n{validator}"), cont.clone())
            }
            // Vector alias (`type V <- Vec[#N, T]` / `Vec[3, T]` /
            // `Vec[T]`): no class is added (R already distinguishes
            // atomic vector kinds via `is.*`/implicit class), so the
            // pipeline is the same shape as a primitive alias —
            // constructor delegates straight to the validator — plus
            // an optional length check when the size index is a
            // concrete literal.
            Type::Vec(VecType::Vector, _, elem_type, _) => {
                use crate::components::r#type::tint::Tint;
                let constructor = format!("{name} <- function(x) {{\n  validate_{name}(x)\n}}");
                let elem_check = record_field_class(elem_type.as_ref(), cont).map(|cls| {
                    format!(
                        "  if (!inherits(x, \"{cls}\")) stop(\"Validation failed for type {name}: expected vector of {cls}\")\n"
                    )
                }).unwrap_or_default();
                let size_check = if let Some(Type::Integer(Tint::Val(n), _)) = typ_for_dispatch.vec_length() {
                    format!(
                        "  if (length(x) != {n}) stop(paste0(\"Validation failed for type {name}: expected length {n}, got \", length(x)))\n"
                    )
                } else {
                    String::new()
                };
                let validator = format!("validate_{name} <- function(x) {{\n{elem_check}{size_check}  x\n}}");
                (format!("{constructor}\n{validator}"), cont.clone())
            }
            // Array alias (`type A <- [#N, T]` / `[3, T]` / bare
            // brackets, and the explicit `Array[#N, T]` spelling —
            // both `VecType::S3` and `VecType::Array` produce the
            // same runtime shape): the literal/constructor-call
            // transpilation already wraps elements in `typed_vec`
            // (see `Lang::Array`/`Lang::ArrayConstructorCall`), so
            // this alias just needs to register the alias name as a
            // `typed_vec` subclass — same annotator/validator shape
            // as a record alias — so generic functions written
            // against `typed_vec` dispatch on it.
            // Atomic-representation array alias (step ③,
            // unification_arrays.md): the runtime value is a bare R
            // atomic vector, so the pipeline must neither coerce to
            // `typed_vec` nor validate against it. The annotator
            // still appends the alias class (S3 dispatch for
            // alias-typed parameters relies on it); `c()`/subsetting
            // strip it, but TypR re-annotates from the static type.
            Type::Vec(VecType::S3, _, elem_type, _) | Type::Vec(VecType::Array, _, elem_type, _)
                if cont.atomic_array_elem(typ).is_some() =>
            {
                use crate::components::r#type::tint::Tint;
                let constructor = format!("{name} <- function(x) {{\n  typr_as_{name}(x)\n}}");
                let supertype_class_str = array_supertype_class_str(&name, typ, cont);
                let annotator = format!(
                    "typr_as_{name} <- function(x) {{\n  if (!inherits(x, \"{name}\")) class(x) <- c(\"{name}\"{supertype_class_str}, class(x))\n  x <- validate_{name}(x)\n  x <- validate(x)\n  x\n}}{public}", public = cont.public_coercer(&name)
                );
                // A vector that holds nothing but `NA` is `logical` for R.
                let holds_na = missing_values::without_na(cont, typ).is_some();
                let all_na = if holds_na { " || all(is.na(x))" } else { "" };
                let (open, close) = if holds_na {
                    ("!(", " || all(is.na(x)))")
                } else {
                    ("!", "")
                };
                let na_rm = if holds_na { ", na.rm = TRUE" } else { "" };
                let elem_check = match cont.atomic_array_elem(typ) {
                    Some(Type::Integer(_, _)) => format!(
                        "  if (!(is.integer(x) || (is.numeric(x) && all(x == trunc(x){na_rm})){all_na})) stop(\"Validation failed for type {name}: expected an integer vector\")\n"
                    ),
                    Some(Type::Char(_, _)) => format!(
                        "  if ({}is.character(x){}) stop(\"Validation failed for type {name}: expected a character vector\")\n", open, close
                    ),
                    Some(Type::Boolean(_, _)) => format!(
                        "  if (!is.logical(x)) stop(\"Validation failed for type {name}: expected a logical vector\")\n"
                    ),
                    _ => format!(
                        "  if ({}is.numeric(x){}) stop(\"Validation failed for type {name}: expected a numeric vector\")\n", open, close
                    ),
                };
                let size_check = if let Some(Type::Integer(Tint::Val(n), _)) = typ_for_dispatch.vec_length() {
                    format!(
                        "  if (length(x) != {n}) stop(paste0(\"Validation failed for type {name}: expected length {n}, got \", length(x)))\n"
                    )
                } else {
                    String::new()
                };
                let validator = format!("validate_{name} <- function(x) {{\n{elem_check}{size_check}  x\n}}");
                (format!("{constructor}\n{annotator}\n{validator}"), cont.clone())
            }
            Type::Vec(VecType::S3, _, elem_type, _) | Type::Vec(VecType::Array, _, elem_type, _) => {
                use crate::components::r#type::tint::Tint;
                let constructor = format!(
                    "{name} <- function(x) {{\n  if (!inherits(x, \"typed_vec\")) x <- typed_vec(x)\n  typr_as_{name}(x)\n}}"
                );
                let supertype_class_str = array_supertype_class_str(&name, typ, cont);
                let annotator = format!(
                    "typr_as_{name} <- function(x) {{\n  if (!inherits(x, \"{name}\")) class(x) <- c(\"{name}\"{supertype_class_str}, class(x))\n  x <- validate_{name}(x)\n  x <- validate(x)\n  x\n}}{public}", public = cont.public_coercer(&name)
                );
                let elem_check = record_field_class(elem_type.as_ref(), cont).map(|cls| {
                    format!(
                        "  if (!all(vapply(x$data, inherits, logical(1), \"{cls}\"))) stop(\"Validation failed for type {name}: expected elements of class {cls}\")\n"
                    )
                }).unwrap_or_default();
                let size_check = if let Some(Type::Integer(Tint::Val(n), _)) = typ_for_dispatch.vec_length() {
                    format!(
                        "  if (length(x) != {n}) stop(paste0(\"Validation failed for type {name}: expected length {n}, got \", length(x)))\n"
                    )
                } else {
                    String::new()
                };
                let validator = format!(
                    "validate_{name} <- function(x) {{\n  if (!inherits(x, \"typed_vec\")) stop(\"Validation failed for type {name}: expected typed_vec\")\n{elem_check}{size_check}  x\n}}"
                );
                (format!("{constructor}\n{annotator}\n{validator}"), cont.clone())
            }
            Type::Operator(_, _, _, _) => {
                // Union alias: generate the full constructor/annotator/
                // validator pipeline for each variant (see
                // validation_variant_d_union.md).
                let union_name = &name;
                let members = flatten_operator_union(typ);
                let bare_checks = validators::bare_check(cont, &name, typ);
                let scalar_validator = if bare_checks.is_empty() {
                    String::new()
                } else {
                    format!("validate_{name} <- function(x) {{\n{bare_checks}  x\n}}\n")
                };
                let scalar_coercer = if has_coerce_annotation(help_data) {
                    format!("coerce_{name} <- function(x) {{\n  validate_{name}(x)\n}}\n")
                } else {
                    String::new()
                };
                // Sort for deterministic output
                let mut members_vec: Vec<Type> = members.into_iter().collect();
                members_vec.sort_by_key(|t| t.pretty2());
                let constructors: Vec<String> = members_vec
                    .iter()
                    .filter_map(|member| match member {
                        Type::Tag(variant_name, inner, _) => Some(tag_variant_pipeline(
                            variant_name,
                            union_name,
                            inner.as_ref(),
                            cont,
                        )),
                        Type::Alias(alias_name, _, _, _) => {
                            // Look up the record fields for this alias
                            let record_fields = cont
                                .aliases()
                                .find(|(var, _)| var.get_name() == *alias_name)
                                .and_then(|(_, t)| {
                                    if let Type::Record(fields, _) = t {
                                        Some(fields.clone())
                                    } else {
                                        None
                                    }
                                });
                            if let Some(fields) = record_fields {
                                let mut sorted: Vec<&ArgumentType> =
                                    fields.iter().collect();
                                sorted.sort_by_key(|f| f.get_argument_str());
                                let params = sorted
                                    .iter()
                                    .map(|f| f.get_argument_str())
                                    .collect::<Vec<_>>()
                                    .join(", ");
                                let field_args = sorted
                                    .iter()
                                    .map(|f| {
                                        let n = f.get_argument_str();
                                        format!("{n} = {n}")
                                    })
                                    .collect::<Vec<_>>()
                                    .join(", ");
                                Some(format!(
                                    "{alias_name} <- function({params}) {{\n  structure(list({field_args}), class = c(\"{alias_name}\", \"{union_name}\", \"list\"))\n}}"
                                ))
                            } else {
                                None
                            }
                        }
                        _ => None,
                    })
                    .collect();
                let output = if constructors.is_empty() {
                    format!("{scalar_validator}{scalar_coercer}")
                } else {
                    format!("{}\n{}{}", constructors.join("\n"), scalar_validator, scalar_coercer)
                };
                (output, cont.clone())
            }
            Type::Integer(tint, _) => {
                use crate::components::r#type::tint::Tint;
                let validator = match tint {
                    Tint::Val(i) => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.integer(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"integer\", class(x)[1], \"Validation failed for type {name}: expected int\")\n  if (x != {i}L) typr_fail(\"{name}\", \"\", \"not_in_set\", \"one of {i}\", format(x), \"Validation failed for type {name}: expected literal {i}\")\n  x\n}}"
                    ),
                    Tint::Unknown => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.integer(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"integer\", class(x)[1], \"Validation failed for type {name}: expected int\")\n  x\n}}"
                    ),
                };
                let constructor = format!("{name} <- function(x) {{\n  validate_{name}(x)\n}}");
                (format!("{constructor}\n{validator}"), cont.clone())
            }
            Type::Char(tchar, _) => {
                use crate::components::r#type::tchar::Tchar;
                let validator = match tchar {
                    Tchar::Val(s) => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.character(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"character\", class(x)[1], \"Validation failed for type {name}: expected char\")\n  if (x != '{s}') typr_fail(\"{name}\", \"\", \"not_in_set\", \"one of \\\"{s}\\\"\", format(x), \"Validation failed for type {name}: expected literal '{s}'\")\n  x\n}}"
                    ),
                    Tchar::Unknown => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.character(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"character\", class(x)[1], \"Validation failed for type {name}: expected char\")\n  x\n}}"
                    ),
                };
                let constructor = format!("{name} <- function(x) {{\n  validate_{name}(x)\n}}");
                (format!("{constructor}\n{validator}"), cont.clone())
            }
            Type::Boolean(tbool, _) => {
                use crate::components::r#type::tbool::Tbool;
                let validator = match tbool {
                    Tbool::Val(b) => {
                        let r_val = if *b { "TRUE" } else { "FALSE" };
                        format!(
                            "validate_{name} <- function(x) {{\n  if (!is.logical(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"logical\", class(x)[1], \"Validation failed for type {name}: expected bool\")\n  if (x != {r_val}) typr_fail(\"{name}\", \"\", \"not_in_set\", \"one of {r_val}\", format(x), \"Validation failed for type {name}: expected literal {r_val}\")\n  x\n}}"
                        )
                    }
                    Tbool::Unknown => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.logical(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"logical\", class(x)[1], \"Validation failed for type {name}: expected bool\")\n  x\n}}"
                    ),
                };
                let constructor = format!("{name} <- function(x) {{\n  validate_{name}(x)\n}}");
                (format!("{constructor}\n{validator}"), cont.clone())
            }
            Type::Number(tnum, _) => {
                use crate::components::r#type::tnumber::Tnum;
                let validator = match tnum {
                    Tnum::Val(v) => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.numeric(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"numeric\", class(x)[1], \"Validation failed for type {name}: expected num\")\n  if (x != {v}) typr_fail(\"{name}\", \"\", \"not_in_set\", \"one of {v}\", format(x), \"Validation failed for type {name}: expected literal {v}\")\n  x\n}}"
                    ),
                    Tnum::Unknown => format!(
                        "validate_{name} <- function(x) {{\n  if (!is.numeric(x)) typr_fail(\"{name}\", \"\", \"wrong_class\", \"numeric\", class(x)[1], \"Validation failed for type {name}: expected num\")\n  x\n}}"
                    ),
                };
                let constructor = format!("{name} <- function(x) {{\n  validate_{name}(x)\n}}");
                (format!("{constructor}\n{validator}"), cont.clone())
            }
            Type::Tag(tag_name, inner_type, _) => {
                let body_validation = tag_body_validation(&name, inner_type.as_ref());
                let validator = format!(
                    "validate_{name} <- function(x) {{\n  if (x[[1]] != '{tag_name}') stop(\"Validation failed for type {name}: expected tag '{tag_name}'\")\n{body_validation}\n  x\n}}"
                );
                (validator, cont.clone())
            }
            // Alias-to-alias (`type Object <- Circle;`): transparent, so reuse
            // the target's own constructor/validator pipeline under this name
            // instead of generating nothing — otherwise the module export step
            // below (`module$Object <- Object`) would reference a binding that
            // was never created.
            Type::Alias(target_name, ..) => (format!("{name} <- {target_name}"), cont.clone()),
            _ => ("".to_string(), cont.clone()),
        };
        // RFC-TR-032 parity with `Lang::Let`: `@export` prepends
        // `#' @export` so the generated constructor becomes real R
        // package API (picked up by roxygen2/NAMESPACE), instead of
        // just being visible to other TypR modules like plain `@pub`.
        let alias_code = if *is_export && !alias_code.is_empty() {
            format!("#' @export\n{}", alias_code)
        } else {
            alias_code
        };
        (alias_code, alias_cont)
    }

    #[inline(never)]
    fn to_r_union_constructor(&self, cont: &Context) -> (String, Context) {
        let Lang::UnionConstructor {
            variant_name, fields, ..
        } = self
        else {
            unreachable!("to_r_union_constructor: called on a non-matching expression")
        };
        if fields.is_empty() {
            (format!("{}()", variant_name), cont.clone())
        } else {
            let (body, current_cont) = Translatable::from(cont.clone()).join_arg_val(fields, ", ").into();
            (format!("{}({})", variant_name, body), current_cont)
        }
    }

    #[inline(never)]
    fn to_r_vector(&self, cont: &Context) -> (String, Context) {
        let Lang::Vector { value: vals, .. } = self else {
            unreachable!("to_r_vector: called on a non-matching expression")
        };
        let res = "c(".to_string()
            + &vals
                .iter()
                .map(|x: &Lang| x.to_r(cont).0)
                .collect::<Vec<_>>()
                .join(", ")
            + ")";
        (res, cont.to_owned())
    }

    #[inline(never)]
    fn to_r_sequence(&self, cont: &Context) -> (String, Context) {
        let Lang::Sequence { body: vals, .. } = self else {
            unreachable!("to_r_sequence: called on a non-matching expression")
        };
        let res = if !vals.is_empty() {
            "c(".to_string()
                + &vals
                    .iter()
                    .map(|x: &Lang| "list(".to_string() + &x.to_r(cont).0 + ")")
                    .collect::<Vec<_>>()
                    .join(", ")
                + ")"
        } else {
            "c(list())".to_string()
        };
        (res, cont.to_owned())
    }

    #[inline(never)]
    fn to_r_test_block(&self, cont: &Context) -> (String, Context) {
        let Lang::TestBlock {
            value: body,
            help_data: h,
        } = self
        else {
            unreachable!("to_r_test_block: called on a non-matching expression")
        };
        let file_name = test_file_name_from_source(&h.get_file_name());

        let file_path = format!("tests/testthat/{}", file_name);
        let body_str = body.to_r(cont).0;
        // RFC-TR-031: bring `@testable` private members of the enclosing
        // module into scope (e.g. `sq <- Math$.test_sq`) so the test body
        // can call them by their bare names.
        let content = if cont.test_preamble.is_empty() {
            body_str
        } else {
            format!("{}\n{}", cont.test_preamble.join("\n"), body_str)
        };

        let _ = write_output_file(&file_path, &content);
        ("".to_string(), cont.clone())
    }

    #[inline(never)]
    fn to_r_js_block(&self, cont: &Context) -> (String, Context) {
        let Lang::JSBlock(exp, _id, _h) = self else {
            unreachable!("to_r_js_block: called on a non-matching expression")
        };
        let js_cont = Context::default(); //TODO get js context from memory
        let res = exp.to_js(&js_cont).0;
        (format!("'{}{}'", JS_HEADER, res), cont.clone())
    }

    #[inline(never)]
    fn to_r_while_loop(&self, cont: &Context) -> (String, Context) {
        let Lang::WhileLoop { condition, body, .. } = self else {
            unreachable!("to_r_while_loop: called on a non-matching expression")
        };
        (
            format!("while ({}) {{\n{}\n}}", condition.to_r(cont).0, body.to_r(cont).0),
            cont.clone(),
        )
    }

    #[inline(never)]
    fn to_r_module(&self, cont: &Context) -> (String, Context) {
        let Lang::Module {
            name,
            body,
            module_position: position,
            config,
            ..
        } = self
        else {
            unreachable!("to_r_module: called on a non-matching expression")
        };
        let name_str = if (name == "main") && (config.environment == Environment::Project) {
            "a_main"
        } else {
            name
        };

        // A module that writes its own roxygen2 file (External in Project)
        // gets a dedicated frame so the `@include` deps generated inside its
        // body land in *its* header rather than the enclosing file's.
        let writes_own_file =
            matches!(position, ModulePosition::External) && config.environment == Environment::Project;
        if writes_own_file {
            push_include_frame();
            push_import_from_frame();
        }

        // Use the inner context cached during type-checking when available.
        // Fallback: re-run typing() on the module body (only happens if the
        // cached context is missing, e.g. in isolated transpile-only calls).
        let mut inner_cont = if let Some(cached) = cont.get_module_inner_context(name) {
            // The cached snapshot was taken while typing *this* module's
            // body, mid-compilation — it can't see whole-program registries
            // (record_aliases, the subtype graph) as they stood after later
            // sibling modules were typed (e.g. `Position` declared in a
            // module processed after this one). `cont`, the ambient context
            // at transpile time, has the final, fully-merged picture, so
            // overlay those registries onto the cheap cached snapshot rather
            // than trusting its stale copies.
            let mut cached = cached.clone();
            cached.record_aliases = cont.record_aliases.clone();
            cached.subtypes = cont.subtypes.clone();
            // Same staleness problem for auto-generated structural
            // aliases (`ArrayN`/`RecordN`/…) hoisted into the outer
            // scope from *other* modules after this one was typed —
            // pull those in too so this module's own class chains
            // (`class(x) <- c(..., "Record1", ...)`) still see them.
            cached.typing_context = cached.typing_context.clone().hoist_aliases(&cont.typing_context);
            cached
        } else {
            let module_expr = if body.len() > 1 {
                Lang::Lines {
                    value: body.to_vec(),
                    help_data: HelpData::default(),
                }
            } else {
                body.first().cloned().unwrap_or(Lang::Empty(HelpData::default()))
            };
            typing(&cont.clone().set_in_module_body(), &module_expr).context
        };

        // RFC-TR-031: in a test build, give any `Test { ... }` block in this
        // module access to its `@testable` private members by binding their
        // bare names to the exposed `M$.test_<name>` aliases at the top of the
        // generated test file (see `Lang::TestBlock` below).
        if cont.get_test_mode() {
            let preamble: Vec<String> = body
                .iter()
                .filter_map(|lang| match lang {
                    Lang::Let {
                        variable: var,
                        is_testable: true,
                        ..
                    } => Var::from_language(*var.clone()).map(|v| {
                        let raw = module_member_name(&v);
                        format!("{} <- {}$`.test_{}`", raw, name_str, raw.trim_matches('`'))
                    }),
                    _ => None,
                })
                .collect();
            inner_cont = inner_cont.set_test_preamble(preamble);
        }

        // C1: partition body into file-level imports (mod foo; / External sub-modules)
        // and runtime content. Imports are processed first so their side-effects
        // (file writes, register_include) happen before the new.env binding, and
        // their output is emitted outside the local({}) block.
        let (import_langs, runtime_langs): (Vec<_>, Vec<_>) = body.iter().partition(|lang| {
            matches!(
                lang,
                Lang::ModuleImport { .. }
                    | Lang::ImportFrom { .. }
                    | Lang::Module {
                        module_position: ModulePosition::External,
                        ..
                    }
            )
        });

        let imports_parts: Vec<String> = import_langs
            .iter()
            .map(|lang| lang.to_r(&inner_cont).0)
            .filter(|s| !s.is_empty())
            .collect();
        let imports_preamble = if imports_parts.is_empty() {
            String::new()
        } else {
            imports_parts.join("\n") + "\n"
        };

        let body_content = runtime_langs
            .iter()
            .map(|lang| match (*lang).clone() {
                // A member of a module is exported through its module, below.
                Lang::Let {
                    variable,
                    r#type,
                    expression,
                    is_testable,
                    is_export,
                    help_data,
                    ..
                } => {
                    Lang::Let {
                        variable,
                        r#type,
                        expression,
                        is_public: false,
                        is_testable,
                        is_export,
                        help_data,
                    }
                    .to_r(&inner_cont)
                    .0
                }
                other => other.to_r(&inner_cont).0,
            })
            .collect::<Vec<_>>()
            .join("\n");

        // Build exports (inside local) and generics (outside local) for @pub/@export members
        let mut exports: Vec<String> = Vec::new();
        let mut generics: Vec<String> = Vec::new();
        let mut generic_exports: Vec<String> = Vec::new();
        // RFC-TR-032: @export members also get a top-level #' @export re-export
        let mut package_exports: Vec<String> = Vec::new();

        for lang in body.iter() {
            if let Lang::Let {
                variable: var,
                is_public: true,
                is_export,
                ..
            } = lang
            {
                if let Some(v) = Var::from_language(*var.clone()) {
                    let raw_name = module_member_name(&v);
                    // Use `inner_cont`, not `cont`: `body_content` above rendered
                    // this same `Let` via `inner_cont` (the re-typed module-body
                    // context), so `display_type`'s alias lookup must use the same
                    // context here or it can resolve the same structural type to a
                    // *different* auto-named alias (e.g. the function gets defined
                    // as `animate_move.Record4` but exported/registered as
                    // `animate_move.Record1` — a dangling reference at R runtime).
                    let typed_name = module_member_binding(&v, &inner_cont);

                    // Export the (possibly type-suffixed) member into the module env
                    exports.push(format!("{}${} <- {}", name_str, typed_name, typed_name));

                    // RFC-TR-032: @export also surfaces as a package-level function
                    if *is_export {
                        package_exports.push(format!("#' @export\n{} <- {}${}", raw_name, name_str, typed_name));
                    }

                    // For typed functions: register as S3 method and create generic
                    let var_type = v.get_type();
                    let is_overload =
                        definitions::unique_name_at(&inner_cont, &v.get_name(), &v.get_help_data()).is_some();
                    if !var_type.is_empty() && typed_name != raw_name && !is_overload {
                        let class_name = inner_cont.get_class_unquoted(&var_type);
                        exports.push(format!(
                            "registerS3method(\"{}\", \"{}\", {})",
                            raw_name.trim_matches('`'),
                            class_name,
                            typed_name
                        ));

                        let generic_def = format!(
                            "{} <- function(x, ...) UseMethod(\"{}\")",
                            raw_name,
                            raw_name.trim_matches('`')
                        );
                        if !generics.contains(&generic_def) {
                            generics.push(generic_def);
                            generic_exports.push(format!("{}${} <- {}", name_str, raw_name, raw_name));
                        }

                        // The method implementation itself (e.g. `do.Object`) is only
                        // bound inside `local({...})`, so it never becomes a top-level
                        // binding that load_module.R's dependency-copy step can see.
                        // `registerS3method` alone doesn't help here either: it relies
                        // on a real package namespace, which a `sys.source`'d module env
                        // is not. Re-expose it at top level (outside local) from the
                        // module env so UseMethod can find `typed_name` via normal
                        // lexical scoping from any file that imports this module.
                        generic_exports.push(format!("{} <- {}${}", typed_name, name_str, typed_name));

                        // Same gap as above, but for the `.default` fallback (soundness_plan.md
                        // D.2): the `Lang::Let` arm above emits `raw_name.default <-
                        // typed_name` right next to `typed_name` itself whenever the dispatch
                        // param is a pure interface or a `Foreign<T>`-family alias (see the
                        // matching condition there) — that binding is just as local-only as
                        // `typed_name`, so it needs the identical export + re-expose treatment
                        // or it's unreachable from outside the module (a real foreign value's
                        // runtime class never matches `typed_name`'s suffix, so calls from
                        // outside this module can only ever reach it via `.default`).
                        let is_foreign_dispatch = matches!(&var_type, Type::Alias(alias_name, _, _, _) if inner_cont.resolves_to_foreign_alias(alias_name));
                        if class_name != "default"
                            && (is_foreign_dispatch
                                || (facets::interface_facet(&inner_cont, &var_type).is_some()
                                    && facets::record_facet(&inner_cont, &var_type).is_none()))
                        {
                            exports.push(format!("{}${}.default <- {}.default", name_str, raw_name, raw_name));
                            generic_exports.push(format!("{}.default <- {}${}.default", raw_name, name_str, raw_name));
                        }
                    }
                }
            }
            // A *private* typed function is also emitted as an S3 method
            // (`snapshot.StoryBoard`), and its call sites transpile to the
            // bare generic (`snapshot(...)`) — so a generic stub must
            // exist for them too. It stays inside `local({...})`: the
            // sibling methods' closures resolve it lexically, and nothing
            // leaks into the module env or the top level.
            if let Lang::Let {
                variable: var,
                is_public: false,
                ..
            } = lang
            {
                if let Some(v) = Var::from_language(*var.clone()) {
                    let raw_name = module_member_name(&v);
                    let typed_name = module_member_binding(&v, &inner_cont);
                    let var_type = v.get_type();
                    let is_overload =
                        definitions::unique_name_at(&inner_cont, &v.get_name(), &v.get_help_data()).is_some();
                    if !var_type.is_empty() && typed_name != raw_name && !is_overload {
                        let class_name = inner_cont.get_class_unquoted(&var_type);
                        let generic_def = format!(
                            "{} <- function(x, ...) UseMethod(\"{}\")",
                            raw_name,
                            raw_name.trim_matches('`')
                        );
                        if !generics.contains(&generic_def) && !exports.contains(&generic_def) {
                            exports.push(generic_def);
                        }
                        exports.push(format!(
                            "registerS3method(\"{}\", \"{}\", {})",
                            raw_name.trim_matches('`'),
                            class_name,
                            typed_name
                        ));
                    }
                }
            }
            // RFC-TR-032: in a test build, expose `@testable` (and implied-testable
            // `@pub`/`@export`) members as `M$.test_<name>` while keeping them
            // private in the module's regular API.
            if cont.get_test_mode() {
                if let Lang::Let {
                    variable: var,
                    is_testable: true,
                    ..
                } = lang
                {
                    if let Some(v) = Var::from_language(*var.clone()) {
                        let raw_name = module_member_name(&v);
                        // Reference the actual (possibly type-suffixed)
                        // binding emitted in the module body. Must use
                        // `inner_cont` for the same reason as above.
                        let typed_name = module_member_binding(&v, &inner_cont);
                        exports.push(format!(
                            "{}$`.test_{}` <- {}",
                            name_str,
                            raw_name.trim_matches('`'),
                            typed_name
                        ));
                    }
                }
            }
            // Export @pub opaque type constructors into the module environment.
            // Interfaces are compile-time-only structural validators (see CLAUDE.md
            // "Interface Constructors") and generate no R binding at all, so exporting
            // them here would reference an undefined variable (e.g. `object$Animable <-
            // Animable` with `Animable` never assigned).
            if let Lang::Alias {
                identifier: var,
                is_public: true,
                is_export,
                target_type,
                ..
            } = lang
            {
                if !target_type.is_interface() {
                    if let Some(v) = Var::from_language(*var.clone()) {
                        let alias_name = v.get_name();
                        exports.push(format!("{}${} <- {}", name_str, alias_name, alias_name));

                        // RFC-TR-032 parity: @export type aliases also get a
                        // top-level package-level re-export, same as @export
                        // functions above.
                        if *is_export {
                            package_exports.push(format!("#' @export\n{} <- {}${}", alias_name, name_str, alias_name));
                        }
                    }
                }
            }
        }

        let exports_str = if exports.is_empty() {
            String::new()
        } else {
            "\n".to_string() + &exports.join("\n")
        };

        let generics_defs_str = if generics.is_empty() {
            String::new()
        } else {
            generics.join("\n") + "\n"
        };

        let generic_exports_str = if generic_exports.is_empty() {
            String::new()
        } else {
            "\n".to_string() + &generic_exports.join("\n")
        };

        let package_exports_str = if package_exports.is_empty() {
            String::new()
        } else {
            "\n".to_string() + &package_exports.join("\n")
        };

        let content = format!(
            "{}{}{} <- new.env(parent = emptyenv())\nlocal({{\n{}{}\n}}){}{}",
            generics_defs_str,
            imports_preamble,
            name_str,
            body_content,
            exports_str,
            generic_exports_str,
            package_exports_str
        );

        match (position, config.environment) {
            (ModulePosition::Internal, _) => (content, cont.clone()),
            // In WASM mode, inline all external modules instead of writing files
            (ModulePosition::External, Environment::Wasm) => {
                let file_path = format!("{}.R", name_str);
                let _ = write_output_file(&file_path, &content);
                (content, cont.clone())
            }
            (ModulePosition::External, Environment::StandAlone) | (ModulePosition::External, Environment::Repl) => {
                let file_path = format!("{}.R", name_str);
                let _ = write_output_file(&file_path, &content);
                (format!("source('{}')", file_path), cont.clone())
            }
            (ModulePosition::External, Environment::Project) => {
                let file_path = format!("R/{}.R", name_str);
                // Drain the deps collected within this module's body and emit
                // them as top-level `@include` tags in this file's header.
                let nested = pop_include_frame();
                let nested_includes = nested
                    .iter()
                    .map(|f| format!("#' @include {}\n", f))
                    .collect::<String>();
                let nested_imports = pop_import_from_frame()
                    .iter()
                    .map(|e| format!("#' @importFrom {}\n", e))
                    .collect::<String>();
                let project_preamble = "#' @include std.R\n#' @include generic_functions.R\n#' @include types.R\n";
                let _ = write_output_file(
                    &file_path,
                    &format!("{}{}{}{}", project_preamble, nested_includes, nested_imports, content),
                );
                // The enclosing file depends on this one: hoist the tag to its
                // header instead of emitting it inline inside a `local({...})`.
                register_include(&format!("{}.R", name_str));
                (String::new(), cont.clone())
            }
        }
    }

    #[inline(never)]
    fn to_r_use_module(&self, cont: &Context) -> (String, Context) {
        let Lang::UseModule {
            module_path, selector, ..
        } = self
        else {
            unreachable!("to_r_use_module: called on a non-matching expression")
        };
        use crate::components::language::use_lang::UseSelector;

        // Build the R accessor prefix: A::B::C → A$B$C
        let r_path = module_path.join("$");

        // Resolve the module type from context to enumerate public members for wildcards
        let mod_type_opt = (|| {
            let root = cont.get_type_from_variable(&Var::from_name(&module_path[0])).ok()?;
            let mut current = root;
            for seg in module_path.iter().skip(1) {
                current = current.to_module_type().ok()?.get_type_from_name(seg).ok()?;
            }
            current.to_module_type().ok()
        })();

        let bindings: Vec<String> = match selector {
            UseSelector::Wildcard => mod_type_opt
                .map(|mt| {
                    mt.get_public_members()
                        .iter()
                        .map(|m| {
                            let name = m.get_argument_str();
                            format!("{} <- {}${}", name, r_path, name)
                        })
                        .collect()
                })
                .unwrap_or_default(),
            UseSelector::Items(items) => items
                .iter()
                .map(|item| {
                    let local_name = item.alias.as_deref().unwrap_or(&item.name);
                    format!("{} <- {}${}", local_name, r_path, item.name)
                })
                .collect(),
        };

        (bindings.join("\n"), cont.clone())
    }

    #[inline(never)]
    fn to_r_import_from(&self, cont: &Context) -> (String, Context) {
        let Lang::ImportFrom { package, functions, .. } = self else {
            unreachable!("to_r_import_from: called on a non-matching expression")
        };
        let entry = format!("{} {}", package, functions.join(" "));
        register_import_from(&entry);
        ("".to_string(), cont.clone())
    }

    #[inline(never)]
    fn to_r_self_constructor(&self, cont: &Context) -> (String, Context) {
        let Lang::ConstructorCall { fields, spreads, .. } = self else {
            unreachable!("to_r_self_constructor: called on a non-matching expression")
        };
        let base_typ = spreads
            .first()
            .map(|e| typing(cont, e).value)
            .unwrap_or_else(|| Type::Any(HelpData::default()));
        let resolved_name = match &base_typ {
            Type::Alias(alias_name, ..) => cont
                .aliases()
                .find(|(var, _)| var.get_name() == *alias_name)
                .map(|(_, t)| matches!(t, Type::Record(_, _)))
                .unwrap_or(false)
                .then(|| alias_name.clone()),
            _ => None,
        };
        match (resolved_name, spreads.first()) {
            (Some(name), Some(spread_expr)) => {
                // Same codegen as the plain runtime-spread
                // ConstructorCall path below, with the resolved
                // alias name substituted for "Self".
                let (spread_r, current_cont) = spread_expr.to_r(cont);
                let (body, current_cont) = if fields.is_empty() {
                    (format!(".spread = {}", spread_r), current_cont)
                } else {
                    let (overrides, next_cont) = Translatable::from(current_cont).join_arg_val(fields, ", ").into();
                    (format!("{}, .spread = {}", overrides, spread_r), next_cont)
                };
                (format!("{}({})", name, body), current_cont)
            }
            (None, Some(spread_expr)) => {
                // No nominal constructor to call: fall back to the
                // generic spread()-merge used for plain `{ f=e, ...x }`
                // record literals.
                let (base, current_cont) = spread_expr.to_r(cont);
                if fields.is_empty() {
                    (base, current_cont)
                } else {
                    let (overrides, current_cont) = Translatable::from(current_cont).join_arg_val(fields, ", ").into();
                    (format!("spread({}, list({}))", base, overrides), current_cont)
                }
            }
            // No spread: ill-typed (type-checking already reports
            // SelfOutsideContext); nothing sensible to emit.
            (_, None) => ("NULL".to_string(), cont.clone()),
        }
    }

    #[inline(never)]
    fn to_r_spread_constructor(&self, cont: &Context) -> (String, Context) {
        let Lang::ConstructorCall {
            module_path,
            type_name,
            fields,
            spreads,
            ..
        } = self
        else {
            unreachable!("to_r_spread_constructor: called on a non-matching expression")
        };
        // Single runtime `...source` spread (spread_operator3.md): pass the
        // explicit fields plus the spread source straight to the generated
        // constructor's `.spread` parameter — it merges them at runtime via
        // `typr_spread_record` (explicit fields win, extra fields on the
        // source are preserved, unlike the old do.call/spread/select).
        let spread_expr = spreads.first().expect("checked non-empty above");
        let (spread_r, current_cont) = spread_expr.to_r(cont);
        let qualified = if module_path.is_empty() {
            type_name.clone()
        } else {
            format!("{}${}", module_path.join("$"), type_name)
        };
        let (body, current_cont) = if fields.is_empty() {
            (format!(".spread = {}", spread_r), current_cont)
        } else {
            let (overrides, next_cont) = Translatable::from(current_cont).join_arg_val(fields, ", ").into();
            (format!("{}, .spread = {}", overrides, spread_r), next_cont)
        };
        (format!("{}({})", qualified, body), current_cont)
    }

    #[inline(never)]
    fn to_r_constructor_call(&self, cont: &Context) -> (String, Context) {
        let Lang::ConstructorCall {
            module_path,
            type_name,
            fields,
            spread,
            help_data: h,
            ..
        } = self
        else {
            unreachable!("to_r_constructor_call: called on a non-matching expression")
        };
        // With a spread present, statically expand every record field absent
        // from `fields` into a `source$field` access (RFC-TR-033 §5: static
        // expansion, no runtime merge so the record's R class is preserved).
        let all_fields: Vec<ArgumentValue> = match spread {
            Some((spread_path, spread_var, _)) => {
                let resolved_alias = if module_path.is_empty() {
                    cont.get_type_from_aliases(&Var::from_name(type_name))
                } else {
                    resolve_module_member_type(cont, module_path, type_name)
                };
                let record_fields = resolved_alias.and_then(|t| match t.reduce(cont) {
                    Type::Record(fields, _) => Some(fields),
                    _ => None,
                });
                let receiver = {
                    let qualifier = spread_path.split_first().map(|(first, rest)| {
                        rest.iter()
                            .fold(Var::from_name(first).to_language(), |acc, seg| Lang::Operator {
                                operator: Op::Dollar(h.clone()),
                                rhs: Box::new(acc),
                                lhs: Box::new(Var::from_name(seg).to_language()),
                                help_data: h.clone(),
                            })
                    });
                    match qualifier {
                        Some(qualifier) => Lang::Operator {
                            operator: Op::Dollar(h.clone()),
                            rhs: Box::new(qualifier),
                            lhs: Box::new(Var::from_name(spread_var).to_language()),
                            help_data: h.clone(),
                        },
                        None => Var::from_name(spread_var).to_language(),
                    }
                };
                let provided: std::collections::HashSet<String> = fields.iter().map(|f| f.get_argument()).collect();
                let synthetic = record_fields
                    .into_iter()
                    .flatten()
                    .filter(|rf| !provided.contains(&rf.get_argument_str()))
                    .map(|rf| {
                        let field_access = Lang::Operator {
                            operator: Op::Dollar(h.clone()),
                            rhs: Box::new(receiver.clone()),
                            lhs: Box::new(Var::from_name(&rf.get_argument_str()).to_language()),
                            help_data: h.clone(),
                        };
                        ArgumentValue(rf.get_argument_str(), field_access)
                    });
                fields.iter().cloned().chain(synthetic).collect()
            }
            None => fields.clone(),
        };
        let (body, current_cont) = Translatable::from(cont.clone()).join_arg_val(&all_fields, ", ").into();
        let qualified = if module_path.is_empty() {
            type_name.clone()
        } else {
            format!("{}${}", module_path.join("$"), type_name)
        };
        (format!("{}({})", qualified, body), current_cont)
    }

    #[inline(never)]
    fn to_r_array_constructor_call(&self, cont: &Context) -> (String, Context) {
        let Lang::ArrayConstructorCall {
            type_name,
            elements,
            help_data: h,
        } = self
        else {
            unreachable!("to_r_array_constructor_call: called on a non-matching expression")
        };
        let resolved_alias = cont
            .get_type_from_aliases(&Var::from_name(type_name))
            .map(|t| t.reduce(cont));
        let is_atomic_repr = match &resolved_alias {
            Some(Type::Vec(vt, _, _, _)) if vt.is_vector() => true,
            // Step ③ (unification_arrays.md): primitive-element array
            // aliases share the bare-atomic representation.
            Some(t @ Type::Vec(_, _, _, _)) => cont.atomic_array_elem(t).is_some(),
            _ => false,
        };
        if is_atomic_repr {
            // Plain vector alias (`type V <- Vec[#N, T]`): the runtime
            // value is a bare R vector (no `dim`/`typed_vec` wrapper, see
            // the Vec constructor pipeline in `Lang::Alias`), so the
            // elements are simply collected with `c(...)`.
            let inner = elements.iter().map(|el| el.to_r(cont).0).collect::<Vec<_>>().join(", ");
            (format!("{}(c({}))", type_name, inner), cont.clone())
        } else {
            let temp_array = Lang::Array {
                value: elements.clone(),
                help_data: h.clone(),
            };
            let typ = temp_array.typing(cont).value;
            let dimension = ArrayType::try_from(typ)
                .expect("array constructor call should have an array type")
                .get_shape()
                .map(|sha| format!("c({})", sha))
                .unwrap_or_else(|| "c(0)".to_string());
            let lin_array = temp_array
                .linearize_array()
                .iter()
                .map(|lang| lang.to_r(cont).0)
                .collect::<Vec<_>>()
                .join(", ");
            let inner = if lin_array.is_empty() {
                format!("typed_vec(dim = {})", dimension)
            } else {
                format!("typed_vec({}, dim = {})", lin_array, dimension)
            };
            (format!("{}({})", type_name, inner), cont.clone())
        }
    }

    #[inline(never)]
    fn to_r_partial_app(&self, cont: &Context) -> (String, Context) {
        let Lang::PartialApp { .. } = self else {
            unreachable!("to_r_partial_app: called on a non-matching expression")
        };
        let typed = typing(cont, self).lang;
        if matches!(typed, Lang::PartialApp { .. }) {
            ("".to_string(), cont.clone())
        } else {
            typed.to_r(cont)
        }
    }

    #[inline(never)]
    fn to_r_validating_cast(&self, cont: &Context) -> (String, Context) {
        let Lang::ValidatingCast {
            expression,
            type_name,
            literal_type,
            ..
        } = self
        else {
            unreachable!("to_r_validating_cast: called on a non-matching expression")
        };
        // An array literal under a cast emits its raw typed_vec: the
        // cast supplies the annotation, and the literal's own (based
        // on its inferred type, e.g. `[0, Empty]` for `[]`) would be
        // a redundant — usually unregistered → `as.Generic()` — cast.
        // When the cast *target* is an atomic-representation array
        // (step ③), the literal must take the atomic shape driven by
        // the target's element type — an empty literal's own inferred
        // type (`[0, Empty]`) would otherwise pick `typed_vec`.
        let expr_r = if matches!(expression.as_ref(), Lang::Array { .. }) {
            match literal_type.as_ref().and_then(|t| cont.atomic_array_elem(t)) {
                Some(elem) => atomic_array_literal(expression, cont, &elem),
                None => array_literal_raw(expression, cont),
            }
        } else {
            expression.to_r(cont).0
        };
        match literal_type {
            // Inline structural type (`as! [Any, int]` and friends):
            // call the auto-generated `as.ArrayN`-style cast (see
            // `Context::get_type_anotations`) registered for it at
            // typing time, instead of a named `validate_<name>`.
            Some(t) => (format!("{} |> {}", expr_r, cont.get_type_anotation(t)), cont.clone()),
            None => {
                let validated = format!("validate_{}({})", type_name, expr_r);
                let code = match cast_label(type_name, cont) {
                    Some(label) => format!("{validated} |> {label}"),
                    None => validated,
                };
                (code, cont.clone())
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::test_file_name_from_source;
    use crate::components::context::config::{Config, Environment};
    use crate::components::context::Context;
    use crate::components::error_message::help_data::HelpData;
    use crate::components::language::{Lang, ModulePosition};
    use crate::processes::transpiling::translatable::RTranslatable;
    use crate::utils::fluent_parser::FluentParser;

    #[test]
    fn test_block_output_uses_source_basename_for_test_file() {
        assert_eq!(test_file_name_from_source("TypR/coords.ty"), "test-coords.R");
        assert_eq!(
            test_file_name_from_source("/home/user/project/TypR/coords.ty"),
            "test-coords.R"
        );
    }

    #[test]
    fn test_escape_r_string() {
        use super::escape_r_string;
        assert_eq!(escape_r_string("hello"), r#""hello""#);
        assert_eq!(escape_r_string(r#"say "hi""#), r#""say \"hi\"""#);
        assert_eq!(escape_r_string(r"a\b"), r#""a\\b""#);
        assert_eq!(escape_r_string("line1\nline2"), r#""line1\nline2""#);
    }

    /// Interfaces-as-classes + `.default` fallback (hybrid dispatch model).
    /// These go through `parse2` + `TypeChecker` (not `FluentParser`) because
    /// the interface-satisfaction check runs against the *final* whole-program
    /// context — exactly what `TypeChecker::transpile` provides and what
    /// per-statement `FluentParser::run()` chains do not.
    fn transpile_program(stmts: &[&str]) -> String {
        use crate::processes::parsing::parse2;
        use crate::processes::type_checking::type_checker::TypeChecker;
        let tc = stmts.iter().fold(TypeChecker::new(Context::default()), |tc, s| {
            let code = parse2((*s).into()).unwrap();
            tc.typing_no_panic(&code)
        });
        assert!(!tc.has_errors(), "type errors: {:?}", tc.get_errors());
        tc.transpile()
    }

    #[test]
    fn test_record_class_chain_includes_satisfied_interface() {
        // `view` is declared *after* `Point`: satisfaction must still be
        // seen, since transpiling runs on the final context.
        let r = transpile_program(&[
            "type Viewable <- interface { view: (Self) -> char };",
            "type Point <- list { x: int };",
            "let view <- fn(p: Point): char { \"pt\" };",
            "let describe <- fn(v: Viewable): char { view(v) };",
        ]);
        assert!(
            r.contains("class(x) <- c(\"Point\", \"Viewable\", \"list\")"),
            "expected Viewable in Point's class chain, got: {r}"
        );
    }

    #[test]
    fn test_pure_interface_param_function_emits_default_fallback() {
        // Primitives and foreign values never carry interface classes, so a
        // pure-interface method must also register as `.default`.
        let r = transpile_program(&[
            "type Incrementable <- interface { incr: (Self) -> Self };",
            "let incr <- fn(s: int): int { s + 1 };",
            "let double_up <- fn(i: Incrementable): Incrementable { i.incr() };",
        ]);
        assert!(
            r.contains("`double_up.default` <- `double_up.Incrementable`"),
            "expected .default fallback alias, got: {r}"
        );
    }

    #[test]
    fn test_bounded_id_does_not_change_generated_r() {
        // `Lovable@A` is a type-checker-only id: the generated R (S3 method
        // suffix, `.default` fallback, return cast) must match the bare form.
        let header = [
            "type Lovable <- interface { love: (Self) -> int };",
            "type Cat <- list { name: char };",
            "let love <- fn(c: Cat): int { 1 };",
        ];
        let with = |def: &'static str| {
            let mut p = header.to_vec();
            p.push(def);
            transpile_program(&p)
        };
        let bare = with("let idf <- fn(a: Lovable): Lovable { a };");
        let ided = with("let idf <- fn(a: Lovable@A): Lovable@A { a };");
        assert_eq!(bare, ided, "@A must not leak into the generated R");
    }

    #[test]
    fn test_any_first_param_function_is_bound_by_its_own_name() {
        // A first parameter typed `Any` gets no `UseMethod` stub, so the
        // function must be bound under its plain name: a `.default` method
        // alone would leave `describe` undefined at run time (cases/0157).
        let r = transpile_program(&["let describe <- fn(x: Any): char { \"any\" };"]);
        assert!(r.contains("`describe` <-"), "expected a plain binding, got: {r}");
        assert!(!r.contains(".default"), "no `.default` method without a stub, got: {r}");
    }

    #[test]
    fn test_a_closure_gets_the_class_its_callee_dispatches_on() {
        use crate::processes::parsing::parse_from_string;
        use crate::processes::type_checking::type_checker::TypeChecker;
        // `parse2` does not bind the parameters of an implicit closure.
        let transpile = |source: &str| {
            let tc = TypeChecker::new(Context::default()).typing_no_panic(&parse_from_string(source, "t.ty"));
            assert!(!tc.has_errors(), "{source}: {:?}", tc.get_errors());
            tc.transpile()
        };
        for call in [
            "on_int({ a * a });",
            "on_int(\\(val: int) val);",
            "let twice <- { a * 2 }; on_int(twice);",
            "let same <- \\(val: int) val; on_int(same);",
        ] {
            let r = transpile(&format!(
                "let on_int <- fn(fun: (int) -> int): int {{ fun(3) }}; {call}"
            ));
            let emitted = r.rsplit("on_int(").next().unwrap_or_default();
            assert!(
                emitted.contains("|> typr_as_Function"),
                "{call}: no class for `UseMethod`, got: {r}"
            );
        }
        // Only the first argument is dispatched on.
        let r = transpile("let feed <- fn(val: int, fun: (int) -> int): int { fun(val) }; feed(3, { a * a });");
        let emitted = r.rsplit("feed(").next().unwrap_or_default();
        assert!(
            !emitted.contains("|> typr_as_Function"),
            "no cast on a second argument, got: {r}"
        );
    }

    #[test]
    fn test_generic_function_own_type_has_no_self_cast() {
        // soundness_plan.md D.3 (cases/0042): a top-level generic function's
        // own type (e.g. `(T) -> T`) still contains an unresolved generic,
        // so `Context::get_type_anotations()` never emits an `typr_as_FunctionN`
        // definition for its auto-registered structural alias. The transpile
        // site must not call that never-emitted cast either.
        let r_code = FluentParser::new()
            .push("let id <- fn(x: T): T { x };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            !r_code.contains("typr_as_Function"),
            "generic function must not reference an unemitted typr_as_FunctionN self-cast: {}",
            r_code
        );
    }

    #[test]
    fn test_module_foreign_dispatch_default_exported_outside_local() {
        // soundness_plan.md D.2: a @pub fn inside a module whose dispatch
        // param is a Foreign<T>-family alias emits a `describe.default <-
        // describe.Foreign0` fallback binding (same mechanism as
        // `test_pure_interface_param_function_emits_default_fallback`), but
        // that binding lives inside the module's `local({...})` block. It
        // must be re-exported the same way `typed_name` already is, or it's
        // unreachable from any file outside the module — real foreign
        // values never carry the synthetic `.Foreign0` suffix, so `.default`
        // is the only method that could ever catch them.
        let r_code = FluentParser::new()
            .push("type LmModel <- Foreign<Any>;")
            .run()
            .push("module Reporter { @pub let describe <- fn(x: LmModel): int { 1 }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Reporter$describe.default <- describe.default"),
            "missing module-env .default export: {}",
            r_code
        );
        assert!(
            r_code.contains("describe.default <- Reporter$describe.default"),
            "missing top-level .default re-export: {}",
            r_code
        );
    }

    #[test]
    fn test_mixed_intersection_alias_tags_satisfier_but_no_default() {
        // A record & interface intersection alias: satisfying records get the
        // alias in their class chain; no `.default` is emitted since only
        // records (which carry the class) can satisfy the record facet.
        let r = transpile_program(&[
            "type Combined <- list { y: int } & interface { show: (Self) -> char };",
            "type Widget <- list { y: int, label: char };",
            "let show <- fn(w: Widget): char { \"ws\" };",
            "let inspect <- fn(c: Combined): char { show(c) };",
        ]);
        assert!(
            r.contains("class(x) <- c(\"Widget\", \"Combined\", \"list\")"),
            "expected Combined in Widget's class chain, got: {r}"
        );
        assert!(
            !r.contains("inspect.default"),
            "mixed intersection param must not emit a .default fallback, got: {r}"
        );
    }

    #[test]
    fn test_validating_cast_transpiles_to_validate_call() {
        let r_code = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .check_transpiling("x as! Person");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Person(x)"),
            "expected validate_Person(x), got: {}",
            r_str
        );
    }

    #[test]
    fn test_validating_cast_type_is_alias() {
        let typ = FluentParser::new()
            .push("type Person <- list { name: char, age: int };")
            .run()
            .check_typing("x as! Person");
        assert!(
            typ.pretty2().contains("Person"),
            "expected Alias(Person), got: {}",
            typ.pretty2()
        );
    }

    #[test]
    fn test_validating_cast_literal_array_type() {
        // Step ③ (unification_arrays.md): `[Any, int]` is an
        // atomic-representation array — no `typr_as_ArrayN` class is applied.
        let r_code = FluentParser::new().check_transpiling("c() as! [Any, int]");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("c() |> identity()"),
            "expected c() |> identity(), got: {}",
            r_str
        );
    }

    #[test]
    fn test_validating_cast_literal_vec_and_array_keywords() {
        // `Vec[...]` / `Array[...]` prefixes are equivalent to the bare
        // `[...]` form for an inline (non-aliased) cast target.
        let r_code = FluentParser::new().check_transpiling("c() as! Vec[Any, int]");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("c() |> identity()"),
            "expected c() |> identity(), got: {}",
            r_str
        );
    }

    #[test]
    fn test_validating_cast_array_literal_single_annotation() {
        // `[] as! [T]`: the literal's own annotation (its inferred type
        // `[0, Empty]` has no registered alias → `typr_as_Generic()`) must be
        // suppressed; the cast provides the only annotation. Step ③: the
        // atomic cast target drives the empty literal to the typed empty
        // vector (`integer(0)`), never `typed_vec`/`c()` (`c()` is NULL).
        let r_code = FluentParser::new().check_transpiling("[] as! [Any, int]");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("integer(0) |> identity()"),
            "expected integer(0) |> identity(), got: {}",
            r_str
        );
        assert!(
            !r_str.contains("typr_as_Generic"),
            "no typr_as_Generic() should be emitted, got: {}",
            r_str
        );
    }

    #[test]
    fn test_validating_cast_in_constructor_field_registers_alias() {
        // The ArrayN alias registered by an `as!` cast inside a constructor
        // call field must survive to transpile time (the ConstructorCall
        // typing arm used to drop the field-typing sub-context, so the
        // lookup fell back to typr_as_Generic()).
        let r_code = FluentParser::new()
            .push("type Truc <- list { options: [Option] };")
            .run()
            .push("let new_truc <- Truc:{ options = [] as! [Option] };")
            .run()
            .get_r_code();
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("typed_vec(dim = c(0)) |> typr_as_Array0()"),
            "expected the cast to resolve to typr_as_Array0(), got: {}",
            r_str
        );
        assert!(
            !r_str.contains("typr_as_Generic"),
            "no typr_as_Generic() should be emitted, got: {}",
            r_str
        );
    }

    #[test]
    fn test_validating_cast_literal_type_dedup() {
        // Two casts to the same structural type reuse the same auto-generated
        // alias instead of registering a new one each time.
        let r_code = FluentParser::new()
            .push("let a <- c() as! [Any, int];")
            .run()
            .push("let b <- c() as! [Any, int];")
            .run()
            .get_r_code();
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        // Step ③: atomic-representation targets annotate with `identity()`;
        // the shared registration is no longer visible in the emitted R,
        // but both casts must agree on the same (atomic) shape.
        assert_eq!(
            r_str.matches("|> identity()").count(),
            2,
            "expected both casts to emit identity(), got: {}",
            r_str
        );
    }

    #[test]
    fn test_alias_record_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Person <- list { name: char, age: int };");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Person <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("required_fields"),
            "expected field validation, got: {}",
            r_str
        );
    }

    #[test]
    fn test_record_kinded_generic_param_transpiles_without_panic() {
        // Regression for a `get_class` panic ("%T has no class equivalent")
        // when a function parameter/alias is typed with a record-kinded
        // generic (`%T`), e.g. `type Animator<%T> <- %T & list {...}` plus
        // a function spreading a `%T`-typed parameter. `%T` has no fixed
        // runtime R class, so it must fall back to the same `Generic`
        // convention used for plain `T`, never panic.
        let fp = FluentParser::new()
            .push("type Animator<%T> <- %T & list { extra: int };")
            .run()
            .push("let combine <- fn(target: %T): %T { let more <- :{ extra = 1 }; :{ ...target, ...more } };")
            .run();
        assert_eq!(fp.get_last_log(), "The logs are empty");
        let r_code = fp.get_r_code().iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_code.contains("spread(target, more)"),
            "expected the spread merge to transpile, got:\n{}",
            r_code
        );
    }

    #[test]
    fn test_generic_intersection_alias_generates_validator() {
        // An alias mixing a record-kinded generic with a concrete record
        // (`%T & list {...}`) used to produce no R code at all for itself
        // (it fell into the union-alias `Type::Operator` catch-all), while
        // `as! Animator` elsewhere still emitted a call to `validate_Animator`
        // — a dangling reference at actual R runtime. The concrete side's
        // fields are the only part with a fixed runtime shape, so the
        // constructor/annotator/validator pipeline should be generated from
        // them, exactly like a plain `Type::Record` alias.
        let r_code = FluentParser::new().check_transpiling("type Animator<%T> <- %T & list { animations: int };");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("Animator <- function(animations, .spread = NULL)"),
            "expected a constructor for the concrete side's fields, got:\n{}",
            r_str
        );
        assert!(
            r_str.contains("typr_as_Animator <- function(x)"),
            "expected an annotator, got:\n{}",
            r_str
        );
        assert!(
            r_str.contains("validate_Animator <- function(x)")
                && r_str.contains("required_fields <- c(\"animations\")"),
            "expected a validator checking the concrete field, got:\n{}",
            r_str
        );
    }

    #[test]
    fn test_multi_record_intersection_alias_merges_all_fields_into_constructor() {
        // `Alpha & Beta` where both sides are concrete list/record aliases
        // should get a constructor combining every field from every list
        // type in the intersection, not just fall through to no R code at
        // all (which is what happened before `record_facet` was
        // generalized to fold *all* record members together, not just the
        // first found).
        let r_code = FluentParser::new()
            .push("type Alpha <- list { x: int };")
            .run()
            .push("type Beta <- list { y: char };")
            .run()
            .push("type Combo <- Alpha & Beta;")
            .run()
            .get_r_code();
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("Combo <- function(x, y, .spread = NULL)"),
            "expected a constructor merging fields from both Alpha and Beta, got:\n{}",
            r_str
        );
        assert!(
            r_str.contains("typr_as_Combo <- function(x)"),
            "expected an annotator, got:\n{}",
            r_str
        );
        assert!(
            r_str.contains("validate_Combo <- function(x)") && r_str.contains("required_fields <- c(\"x\", \"y\")"),
            "expected a validator checking both merged fields, got:\n{}",
            r_str
        );
    }

    #[test]
    fn test_external_module_project_generates_include() {
        use super::{reset_include_stack, take_main_includes};
        reset_include_stack();
        let module = Lang::Module {
            name: "MyModule".to_string(),
            body: vec![],
            module_position: ModulePosition::External,
            config: Config::default().set_environment(Environment::Project),
            help_data: HelpData::default(),
        };
        let context = Context::default().set_environment(Environment::Project);
        let (r_code, _) = module.to_r(&context);
        // The include is no longer emitted inline; it is hoisted to the enclosing
        // file's header via the include stack.
        assert_eq!(r_code, "", "got: {}", r_code);
        let includes = take_main_includes();
        assert!(
            includes.contains(&"MyModule.R".to_string()),
            "expected MyModule.R to be registered, got: {:?}",
            includes
        );
    }

    #[test]
    fn test_module_transpilation_with_pub() {
        let r_code = FluentParser::new()
            .push("module Math { let sq <- 2; @pub let pi <- 3; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math <- new.env(parent = emptyenv())"),
            "missing env init: {}",
            r_code
        );
        assert!(r_code.contains("local({"), "missing local block: {}", r_code);
        assert!(r_code.contains("Math$pi <- pi"), "missing public export: {}", r_code);
        assert!(
            !r_code.contains("Math$sq"),
            "private member should not be exported: {}",
            r_code
        );
    }

    #[test]
    fn test_partial_app_in_module_transpiles_to_closure() {
        // A `\Truc:{ ok = true }` bound inside a module reaches the transpiler
        // as a raw `Lang::PartialApp` (the `Lang::Module` arm re-renders the
        // original parsed body, not the typed AST). It used to hit the `_ => ""`
        // catch-all, emitting `new_truc <- ` with an empty RHS — R then parsed
        // the *next* statement as the value.
        let r_code = FluentParser::new()
            .push("module M { @pub type Truc <- list { truc: bool, ok: bool }; @pub let new_truc <- \\Truc:{ ok = true }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("function(truc) Truc("),
            "partial app should desugar to a single-hole closure: {}",
            r_code
        );
        assert!(
            !r_code.contains("`new_truc` <- \n"),
            "partial app must not transpile to an empty RHS: {}",
            r_code
        );
    }

    #[test]
    fn test_fn_body_lifted_call_is_vapply_not_direct() {
        // The `Lang::VecFunctionApp` built by the type-checker's vector lift
        // never survives inside a function body (`function()` returns the
        // original expression; `Lines` typing only rebuilds its last
        // statement), so the FunctionApp transpile arm re-derives the lift on
        // the fly. Without it, a non-element-wise callee (`if` in the body)
        // was called directly on the whole vector — a fatal R error since 4.2.
        let r_code = FluentParser::new()
            .set_context(Context::default())
            .push("let clamp <- fn(i: int): int { if (i > 2) { 2 } else { i } };")
            .run()
            .push("let clamp_all <- fn(v: [#N, int]): [#N, int] { clamp(v) };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("vapply(v, function(.typr_x) clamp(.typr_x)"),
            "fn-body lifted call over a non-vectorizable callee must vapply: {}",
            r_code
        );
    }

    #[test]
    fn test_fn_body_lifted_call_over_record_array_alias_uses_vec_apply() {
        // Same fn-body re-lift, composite flavor: an alias of `[Record]`
        // (typed_vec representation) must go through `vec_apply`, never a
        // direct call that would S3-dispatch on the typed_vec itself.
        let r_code = FluentParser::new()
            .set_context(Context::default())
            .push("type Todo <- list { name: char, done: bool };")
            .run()
            .push("type TodoList <- [Todo];")
            .run()
            .push("let check_if_name <- fn(self: Todo, name: char): Todo { self };")
            .run()
            .push("let check <- fn(self: TodoList, name: char): TodoList { check_if_name(self, name) };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("vec_apply(check_if_name, self, name)"),
            "fn-body lifted call over a record-array alias must vec_apply: {}",
            r_code
        );
    }

    #[test]
    fn test_testable_member_hidden_in_normal_build() {
        // Without --test, a @testable member stays fully private.
        let r_code = FluentParser::new()
            .push("module Math { @testable let sq <- fn(x: int): int { x * x }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            !r_code.contains(".test_sq"),
            "testable member must not be exposed in a normal build: {}",
            r_code
        );
    }

    #[test]
    fn test_testable_member_exposed_in_test_build() {
        // With test_mode on, a @testable member is exposed as M$.test_<name>.
        let r_code = FluentParser::new()
            .set_context(Context::empty().set_test_mode(true))
            .push("module Math { @testable let sq <- fn(x: int): int { x * x }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math$`.test_sq` <- sq"),
            "testable member must be exposed in a test build: {}",
            r_code
        );
    }

    #[test]
    fn test_module_transpilation_no_pub() {
        let r_code = FluentParser::new()
            .push("module Empty { let x <- 1; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Empty <- new.env(parent = emptyenv())"),
            "missing env init: {}",
            r_code
        );
        assert!(r_code.contains("local({"), "missing local block: {}", r_code);
        assert!(
            !r_code.contains("Empty$x"),
            "private member should not be exported: {}",
            r_code
        );
    }

    #[test]
    fn test_module_s3_registration_for_typed_pub_fn() {
        let r_code = FluentParser::new()
            .push("module Math { @pub let double <- fn(x: Integer): Integer { x }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math <- new.env(parent = emptyenv())"),
            "missing env init: {}",
            r_code
        );
        assert!(
            r_code.contains("registerS3method(\"double\", \"integer\", double.integer)"),
            "missing S3 registration: {}",
            r_code
        );
        assert!(
            r_code.contains("double <- function(x, ...) UseMethod(\"double\")"),
            "missing generic: {}",
            r_code
        );
        assert!(
            r_code.contains("Math$double <- double"),
            "missing generic export: {}",
            r_code
        );
    }

    #[test]
    fn test_module_no_trailing_semicolon() {
        let r_code = FluentParser::new()
            .push("module Geo { @pub let pi <- 3; }")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Geo <- new.env(parent = emptyenv())"),
            "missing env init: {}",
            r_code
        );
        assert!(r_code.contains("Geo$pi <- pi"), "missing public export: {}", r_code);
    }

    #[test]
    fn test_import_module() {
        let r_code = FluentParser::new()
            .push("module Math { @pub let pi <- 3; }")
            .push("import Math")
            .run()
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math <- new.env(parent = emptyenv())"),
            "missing env init: {}",
            r_code
        );
    }

    #[test]
    fn test_import_module_as_alias() {
        let r_code = FluentParser::new()
            .push("module Math { @pub let pi <- 3; }")
            .push("import Math as Maths")
            .run()
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math <- new.env(parent = emptyenv())"),
            "missing env init: {}",
            r_code
        );
        assert!(
            r_code.contains("Maths <- Math") || r_code.contains("`Maths` <- Math"),
            "missing alias assignment: {}",
            r_code
        );
    }

    #[test]
    fn test_use_items_transpiles() {
        let r_code = FluentParser::new()
            .push("module Math { @pub let pi <- 3; @pub let e <- 2; };")
            .push("use Math::{pi, e as euler};")
            .run()
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(r_code.contains("pi <- Math$pi"), "missing pi binding: {}", r_code);
        assert!(r_code.contains("euler <- Math$e"), "missing euler binding: {}", r_code);
    }

    #[test]
    fn test_use_wildcard_transpiles() {
        let r_code = FluentParser::new()
            .push("module Math { @pub let pi <- 3; @pub let e <- 2; let secret <- 0; };")
            .push("use Math::*;")
            .run()
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(r_code.contains("pi <- Math$pi"), "missing pi binding: {}", r_code);
        assert!(r_code.contains("e <- Math$e"), "missing e binding: {}", r_code);
        assert!(
            !r_code.contains("secret <- Math$secret"),
            "private member must not be imported: {}",
            r_code
        );
    }

    // RFC-TR-032 @export tests

    #[test]
    fn test_export_at_top_level_prepends_roxygen_tag() {
        let r_code = FluentParser::new()
            .push("@export let answer <- 42;")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(r_code.contains("#' @export"), "missing #' @export tag: {}", r_code);
        assert!(r_code.contains("answer"), "missing assignment: {}", r_code);
    }

    #[test]
    fn test_export_type_alias_prepends_roxygen_tag_on_constructor() {
        let r_code = FluentParser::new()
            .push("@export type Point <- list { x: int, y: int };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(r_code.contains("#' @export"), "missing #' @export tag: {}", r_code);
        assert!(r_code.contains("Point <- function"), "missing constructor: {}", r_code);
    }

    #[test]
    fn test_pub_type_alias_does_not_get_roxygen_tag() {
        let r_code = FluentParser::new()
            .push("@pub type Point <- list { x: int, y: int };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(!r_code.contains("#' @export"), "unexpected #' @export tag: {}", r_code);
    }

    #[test]
    fn test_export_in_module_is_public_and_package_exported() {
        let r_code = FluentParser::new()
            .push("module Math { @export let norm <- fn(x: int): int { x }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math$norm <- norm"),
            "missing module export: {}",
            r_code
        );
        assert!(r_code.contains("#' @export"), "missing roxygen export tag: {}", r_code);
        assert!(
            r_code.contains("norm <- Math$norm"),
            "missing package-level re-export: {}",
            r_code
        );
    }

    #[test]
    fn test_export_type_alias_in_module_is_public_and_package_exported() {
        let r_code = FluentParser::new()
            .push("module Shapes { @export type Point <- list { x: int, y: int }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Shapes$Point <- Point"),
            "missing module export: {}",
            r_code
        );
        assert!(r_code.contains("#' @export"), "missing roxygen export tag: {}", r_code);
        assert!(
            r_code.contains("Point <- Shapes$Point"),
            "missing package-level re-export: {}",
            r_code
        );
    }

    #[test]
    fn test_export_in_module_test_build_adds_test_alias() {
        let r_code = FluentParser::new()
            .set_context(Context::empty().set_test_mode(true))
            .push("module Math { @export let norm <- fn(x: int): int { x }; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math$`.test_norm` <- norm"),
            "export member must get .test_ alias in test build: {}",
            r_code
        );
    }

    #[test]
    fn test_pub_in_module_test_build_adds_test_alias() {
        let r_code = FluentParser::new()
            .set_context(Context::empty().set_test_mode(true))
            .push("module Math { @pub let pi <- 3; };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_code.contains("Math$`.test_pi` <- pi"),
            "@pub member must get .test_ alias in test build (RFC-TR-032 §3.2): {}",
            r_code
        );
    }

    #[test]
    fn test_array_constructor_call_transpilation() {
        let r_code = FluentParser::new()
            .push("type Bits <- [Any, int];")
            .run()
            .push("let b <- Bits:[1, 2, 3];")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        // Step ③ (unification_arrays.md): `Bits` targets a primitive-element
        // array → atomic representation, so the constructor receives a bare
        // `c(...)` instead of a `typed_vec`.
        assert!(
            r_code.contains("Bits(c("),
            "expected Bits(c(...)) constructor: {}",
            r_code
        );
        assert!(
            !r_code.contains("typed_vec"),
            "no typed_vec for an atomic-representation alias: {}",
            r_code
        );
    }

    #[test]
    fn test_record_alias_return_no_constructor_pipe() {
        // A function returning a record alias must NOT get `|> TypeName()` in
        // its body — the constructor takes specific named fields, not a single
        // value, so piping the body result through it would fail at runtime.
        let r_code = FluentParser::new()
            .push("type Point <- list { x: int, y: int };")
            .run()
            .push("let incr <- fn(p: Point): Point { Point:{x: (p$x+1), y: (p$y+1)} };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        // The method definition must not contain `|> Point()` inside the body
        assert!(
            !r_code.contains("}) |> Point()"),
            "record alias output conversion should not be added: {}",
            r_code
        );
        // The method should still be wrapped by typr_as_Generic() or typr_as_FunctionN() for S3 dispatch
        assert!(
            r_code.contains("|> typr_as_Generic()") || r_code.contains("|> Function"),
            "function type annotation should still be applied: {}",
            r_code
        );
    }

    #[test]
    fn test_alias_int_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Meters <- int;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Meters <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("is.integer"),
            "expected is.integer check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_alias_char_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Name <- char;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Name <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("is.character"),
            "expected is.character check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_alias_bool_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Flag <- bool;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Flag <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("is.logical"),
            "expected is.logical check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_alias_num_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Real <- num;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Real <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("is.numeric"),
            "expected is.numeric check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_validating_cast_int() {
        let r_code = FluentParser::new()
            .push("type Meters <- int;")
            .run()
            .check_transpiling("x as! Meters");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Meters(x)"),
            "expected validate_Meters(x), got: {}",
            r_str
        );
    }

    #[test]
    fn test_tag_alias_char_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Hello <- .Hello(char);");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Hello <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x[[1]] != 'Hello'"),
            "expected tag name check, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x[[\"body\"]]"),
            "expected body field check, got: {}",
            r_str
        );
        assert!(
            r_str.contains("is.character"),
            "expected is.character check on body, got: {}",
            r_str
        );
    }

    #[test]
    fn test_tag_alias_int_generates_validator() {
        let r_code = FluentParser::new().check_transpiling("type Count <- .Count(int);");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Count <- function(x)"),
            "expected validator, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x[[1]] != 'Count'"),
            "expected tag name check, got: {}",
            r_str
        );
        assert!(
            r_str.contains("is.integer"),
            "expected is.integer check on body, got: {}",
            r_str
        );
    }

    #[test]
    fn test_tag_alias_with_alias_body_calls_nested_validator() {
        let r_code = FluentParser::new()
            .push("type Name <- char;")
            .run()
            .check_transpiling("type Tagged <- .Tagged(Name);");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Tagged <- function(x)"),
            "expected validator, got: {}",
            r_str
        );
        assert!(
            r_str.contains("validate_Name(x[[\"body\"]])"),
            "expected nested validator call, got: {}",
            r_str
        );
    }

    #[test]
    fn test_union_variant_generates_full_pipeline() {
        // Each union variant gets the same constructor/annotator/validator
        // contract as records (validation_variant_d_union.md §3).
        let r_str = FluentParser::new()
            .check_transpiling("type Shape <- .Circle(num) | .Nothing;")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        // Constructor (payload variant) builds the canonical value then delegates.
        assert!(
            r_str.contains("Circle <- function(x) {")
                && r_str.contains("v <- list(\"Circle\", body = x)")
                && r_str.contains("typr_as_Circle(v)"),
            "expected Circle constructor, got: {r_str}"
        );
        // Annotator sets the enriched class idempotently and validates.
        assert!(
            r_str.contains("typr_as_Circle <- function(x) {")
                && r_str.contains("class(x) <- c(\"Circle\", \"Shape\", \"Tag\", \"list\")")
                && r_str.contains("x <- validate_Circle(x)")
                && r_str.contains("x <- validate(x)"),
            "expected Circle annotator, got: {r_str}"
        );
        // Internal validator checks tag identity and payload type.
        assert!(
            r_str.contains("validate_Circle <- function(x) {")
                && r_str.contains("x[[1]] != 'Circle'")
                && r_str.contains("is.numeric(x[[\"body\"]])"),
            "expected Circle validator, got: {r_str}"
        );
        // Empty variant has a zero-arg constructor and no body.
        assert!(
            r_str.contains("Nothing <- function() {") && r_str.contains("x <- list(\"Nothing\")"),
            "expected Nothing constructor, got: {r_str}"
        );
    }

    #[test]
    fn test_tag_literal_canonical_representation() {
        // A `.Circle(..)` literal must produce the same runtime shape as the
        // variant constructor: tag in position 1, payload under `body`, class
        // enriched with the union name (validation_variant_d_union.md §2).
        let r_str = FluentParser::new()
            .push("type Shape <- .Circle(num) | .Square(num);")
            .run()
            .check_transpiling(".Circle(3.14)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("structure(list('Circle', body =")
                && r_str.contains("class = c('Circle', 'Shape', 'Tag', 'list')"),
            "expected canonical tag literal with union class, got: {r_str}"
        );
    }

    #[test]
    fn test_tag_literal_without_union_omits_union_class() {
        // A tag with no declared union still uses the canonical shape, but the
        // class carries no union name.
        let r_str = FluentParser::new()
            .check_transpiling(".Loose(1)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("structure(list('Loose', body =") && r_str.contains("class = c('Loose', 'Tag', 'list')"),
            "expected canonical tag literal without union class, got: {r_str}"
        );
    }

    #[test]
    fn test_literal_char_alias_generates_exact_validator() {
        let r_code = FluentParser::new().check_transpiling("type Hello <- \"hello\";");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Hello <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x != 'hello'"),
            "expected literal equality check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_literal_int_alias_generates_exact_validator() {
        let r_code = FluentParser::new().check_transpiling("type Byte <- 89;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Byte <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x != 89L"),
            "expected literal equality check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_literal_num_alias_generates_exact_validator() {
        let r_code = FluentParser::new().check_transpiling("type Pi <- 3.14;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Pi <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x != 3.14"),
            "expected literal equality check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_literal_bool_true_alias_generates_exact_validator() {
        let r_code = FluentParser::new().check_transpiling("type Yes <- true;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_Yes <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x != TRUE"),
            "expected literal TRUE check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_literal_bool_false_alias_generates_exact_validator() {
        let r_code = FluentParser::new().check_transpiling("type No <- false;");
        let r_str = r_code.iter().cloned().collect::<Vec<_>>().join("\n");
        assert!(
            r_str.contains("validate_No <- function(x)"),
            "expected validator function, got: {}",
            r_str
        );
        assert!(
            r_str.contains("x != FALSE"),
            "expected literal FALSE check, got: {}",
            r_str
        );
    }

    #[test]
    fn test_record_subtype_includes_supertype_in_s3_class() {
        // Person has all fields of Position, so Person <: Position.
        // The annotator for Person must include "Position" in its class vector
        // so that S3 methods defined on Position dispatch for Person values.
        let r_str = FluentParser::new()
            .push("type Position <- list{ position: int };")
            .run()
            .push("type Person <- list{ name: char, age: int, position: int };")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("class(x) <- c(\"Person\", \"Position\", \"list\")"),
            "expected Person's annotator to include Position, got: {r_str}"
        );
    }

    #[test]
    fn test_array_subtype_includes_supertype_in_s3_class() {
        // Ar3 ([3, int]) is a subtype of both ArGen ([#N, int]) and ArAny
        // ([Any, int]) (Type::is_subtype_raw: a concrete length/element is a
        // subtype of a generic/`Any` one), so Ar3's annotator must inject
        // both other alias names into the S3 class vector, most-specific
        // first (Ar3 <: ArGen <: ArAny), so that S3 methods dispatching on
        // either supertype alias apply to Ar3 values too.
        let r_str = FluentParser::new()
            .push("type ArAny <- [Any, int];")
            .run()
            .push("type ArGen <- [#N, int];")
            .run()
            .push("type Ar3 <- [3, int];")
            .run()
            .get_r_code()
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("class(x) <- c(\"Ar3\", \"ArGen\", \"ArAny\", class(x))"),
            "expected Ar3's annotator to include ArGen and ArAny, got: {r_str}"
        );
    }

    #[test]
    fn test_forced_dispatch_call_binds_directly_to_suffixed_method() {
        // `greet<Personne>(...)` (turbofish-style forced S3 dispatch) must
        // bind straight to `greet.Personne(...)`, bypassing `UseMethod` at
        // runtime, while a plain unforced call stays exactly as it was.
        let r_str = FluentParser::new()
            .push("type Personne <- list{ name: char };")
            .run()
            .push("type Animal <- list{ name: char };")
            .run()
            .push("let greet <- fn(x: Personne, y: Personne): Personne { x };")
            .run()
            .push("let greet <- fn(x: Animal, y: Animal): Animal { x };")
            .run()
            .push("let p1 <- Personne:{ name = \"a\" };")
            .run()
            .push("let p2 <- Personne:{ name = \"b\" };")
            .run()
            .check_transpiling("greet<Personne>(p1, p2)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("greet.Personne(p1, p2)"),
            "expected a direct `greet.Personne(...)` call, got: {r_str}"
        );
    }

    #[test]
    fn test_unforced_call_stays_plain() {
        let r_str = FluentParser::new()
            .push("type Personne <- list{ name: char };")
            .run()
            .push("type Animal <- list{ name: char };")
            .run()
            .push("let greet <- fn(x: Personne, y: Personne): Personne { x };")
            .run()
            .push("let greet <- fn(x: Animal, y: Animal): Animal { x };")
            .run()
            .push("let p1 <- Personne:{ name = \"a\" };")
            .run()
            .push("let p2 <- Personne:{ name = \"b\" };")
            .run()
            .check_transpiling("greet(p1, p2)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("greet(p1, p2)") && !r_str.contains("greet.Personne(p1, p2)"),
            "expected a plain, unsuffixed `greet(...)` call relying on runtime UseMethod dispatch, got: {r_str}"
        );
    }

    #[test]
    fn test_forced_dispatch_any_binds_to_default() {
        // `greet<Any>(...)` must bind to the `.default` fallback — mirroring
        // the same `Any -> .default` precedent already used at the
        // definition site (see the `Lang::Let` arm above), not to a literal
        // `.Any` suffix.
        let r_str = FluentParser::new()
            .push("type Personne <- list{ name: char };")
            .run()
            .push("let greet <- fn(x: Personne, y: Personne): Personne { x };")
            .run()
            .push("let greet <- fn(x: Any, y: Any): Any { x };")
            .run()
            .push("let p1 <- Personne:{ name = \"a\" };")
            .run()
            .push("let p2 <- Personne:{ name = \"b\" };")
            .run()
            .check_transpiling("greet<Any>(p1, p2)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("greet.default(p1, p2)"),
            "expected a direct `greet.default(...)` call, got: {r_str}"
        );
    }

    #[test]
    fn test_record_without_supertype_keeps_plain_class() {
        // Position has no other record supertype, so its class stays c("Position", "list").
        let r_str = FluentParser::new()
            .check_transpiling("type Position <- list{ position: int };")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("class(x) <- c(\"Position\", \"list\")"),
            "expected Position's annotator with no supertype, got: {r_str}"
        );
    }

    #[test]
    fn test_import_from_qualifies_call_site() {
        // @importFrom dplyr filter should make filter(a, b) transpile to dplyr::filter(a, b).
        let r_str = FluentParser::new()
            .push("@importFrom dplyr filter;")
            .run()
            .push("@filter: (Any, Any) -> Any;")
            .run()
            .check_transpiling("filter(df, cond)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("dplyr::filter("),
            "expected dplyr::filter(...), got: {r_str}"
        );
    }

    #[test]
    fn test_import_from_multiple_fns() {
        // Multiple functions from the same package should each be qualified independently.
        let r_str = FluentParser::new()
            .push("@importFrom dplyr filter mutate;")
            .run()
            .push("@mutate: (Any, Any) -> Any;")
            .run()
            .check_transpiling("mutate(df, z)")
            .iter()
            .cloned()
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            r_str.contains("dplyr::mutate("),
            "expected dplyr::mutate(...), got: {r_str}"
        );
    }
}
