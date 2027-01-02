//! Per-field checks of the generated `validate_<Type>` functions (decisions
//! 0038 and 0039).
//!
//! A field is checked against its whole declared type: base class, `NA`
//! (rejected unless the type includes `na`), literal unions, refinements,
//! array elements and nested records. Nested records are checked structurally
//! and inline: a value read from JSON carries no S3 class, and a record
//! declared in another module has no `validate_<Type>` in scope.

use crate::components::context::Context;
use crate::components::language::r_name_string;
use crate::components::language::var::Var;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::refinement::RefinementSet;
use crate::components::r#type::tbool::Tbool;
use crate::components::r#type::tchar::Tchar;
use crate::components::r#type::tint::Tint;
use crate::components::r#type::tnumber::Tnum;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::transpiling::refinement_checks::wrap_set;
use crate::processes::transpiling::{escape_r_string, escape_r_string_content};
use crate::processes::type_checking::facets;
use crate::processes::type_checking::flatten_operator_union;
use crate::processes::type_checking::indexing;
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::unification::type_substitution;
use std::collections::HashSet;

/// The definition of the alias `name`, `None` when it has none to look at.
pub(crate) fn resolve_alias(context: &Context, name: &str, params: &[Type]) -> Option<Type> {
    let var = Var::from_type(Type::Alias(
        name.to_string(),
        params.to_vec(),
        false,
        Default::default(),
    ))?;
    let (target, generics) = context.get_matching_alias_signature(&var)?;
    if matches!(&target, Type::Alias(other, ..) if other == name) {
        return None;
    }
    let substitutions: Vec<(Type, Type)> = generics.into_iter().zip(params.iter().cloned()).collect();
    Some(type_substitution(&target, &substitutions))
}

/// How generated R reads the field `name` of `x`, of type `type_name`. Where the
/// program defines `[[` for that type, `x[["name"]]` would call it.
fn field_read(context: &Context, type_name: &str, name: &str) -> String {
    let typ = Type::Alias(type_name.to_string(), vec![], false, Default::default());
    if indexing::defines(context, &typ, indexing::ELEMENT) {
        format!(".subset2(x, \"{name}\")")
    } else {
        format!("x[[\"{name}\"]]")
    }
}

/// R statements checking every field of the record (or every column of the
/// data frame) `type_name`. Fields whose type has no runtime shape (generics,
/// functions, tagged unions…) produce nothing: only their presence is checked.
pub fn field_checks(context: &Context, type_name: &str, fields: &[&ArgumentType], column: bool) -> String {
    let mut checker = Checker {
        context,
        type_name,
        column,
        expanding: HashSet::from([type_name.to_string()]),
        loops: 0,
    };
    let mut lines = Vec::new();
    for field in fields {
        let name = r_name_string(&field.get_argument_str());
        let target = Target {
            accessor: field_read(context, type_name, &name),
            path: name,
            nullable: false,
            in_column: column,
            in_array: false,
        };
        checker.check(&field.body_type(), &target, &mut lines);
    }
    lines.iter().map(|l| format!("  {l}\n")).collect()
}

/// Statements checking a bare scalar/list value for a public alias.
pub fn bare_check(context: &Context, type_name: &str, typ: &Type) -> String {
    let mut checker = Checker {
        context,
        type_name,
        column: false,
        expanding: HashSet::from([type_name.to_string()]),
        loops: 0,
    };
    let target = Target {
        accessor: "x".to_string(),
        path: "".to_string(),
        nullable: false,
        in_column: false,
        in_array: false,
    };
    let mut lines = Vec::new();
    checker.check(typ, &target, &mut lines);
    lines.iter().map(|l| format!("  {l}\n")).collect()
}

/// Lossless field conversions for a generated `coerce_<Type>`.
pub fn coerce_fields(context: &Context, type_name: &str, fields: &[&ArgumentType]) -> String {
    let mut lines = Vec::new();
    for field in fields {
        let name = r_name_string(&field.get_argument_str());
        let typ = field.body_type();
        coerce_field(context, type_name, &name, &typ, &mut lines);
    }
    lines.join("\n") + if lines.is_empty() { "" } else { "\n" }
}

#[derive(Clone, Copy)]
enum CoercionBase {
    Int,
    Num,
    Bool,
    Char,
}

fn coercion_base(context: &Context, typ: &Type, visited: &mut HashSet<String>) -> Option<CoercionBase> {
    match typ {
        Type::Integer(..) => Some(CoercionBase::Int),
        Type::Number(..) => Some(CoercionBase::Num),
        Type::Boolean(..) => Some(CoercionBase::Bool),
        Type::Char(..) => Some(CoercionBase::Char),
        Type::Alias(name, params, _, _) => {
            if !visited.insert(name.clone()) {
                return None;
            }
            let resolved = resolve_alias(context, name, params);
            let base = resolved
                .or_else(|| match reduce_type(context, typ) {
                    reduced if !matches!(reduced, Type::Alias(..)) => Some(reduced),
                    _ => None,
                })
                .and_then(|definition| coercion_base(context, &definition, visited));
            visited.remove(name);
            base
        }
        Type::Refined(base, _, _) | Type::Exact(base, _) => coercion_base(context, base, visited),
        Type::Operator(TypeOperator::Intersection, ..) => {
            let reduced = reduce_type(context, typ);
            if matches!(reduced, Type::Operator(TypeOperator::Intersection, ..)) {
                None
            } else {
                coercion_base(context, &reduced, visited)
            }
        }
        Type::Operator(TypeOperator::Union, ..) => {
            let mut members: Vec<Type> = flatten_operator_union(typ).into_iter().collect();
            members.retain(|member| !matches!(member, Type::NA(_) | Type::Null(_)));
            if members.is_empty() {
                return None;
            }
            let mut result = None;
            for member in members {
                let base = coercion_base(context, &member, visited);
                if let Some(base) = base {
                    let same = matches!(
                        (&result, base),
                        (None, _)
                            | (Some(CoercionBase::Int), CoercionBase::Int)
                            | (Some(CoercionBase::Num), CoercionBase::Num)
                            | (Some(CoercionBase::Bool), CoercionBase::Bool)
                            | (Some(CoercionBase::Char), CoercionBase::Char)
                    );
                    if !same {
                        return None;
                    }
                    result = Some(base);
                } else if matches!(
                    member,
                    Type::Integer(Tint::Unknown, _)
                        | Type::Number(Tnum::Unknown, _)
                        | Type::Boolean(Tbool::Unknown, _)
                        | Type::Char(Tchar::Unknown, _)
                ) {
                    return None;
                }
            }
            result
        }
        Type::Vec(_, _, element, _) => coercion_base(context, element, visited),
        _ => None,
    }
}

fn coerce_field(context: &Context, type_name: &str, name: &str, typ: &Type, lines: &mut Vec<String>) {
    let read = field_read(context, type_name, name);
    if let Type::Vec(_, _, element, _) = typ {
        let mut visited = HashSet::new();
        if let Some(base) = coercion_base(context, element, &mut visited) {
            if matches!(base, CoercionBase::Int | CoercionBase::Num | CoercionBase::Bool) {
                let helper = match base {
                    CoercionBase::Int => "typr_coerce_int",
                    CoercionBase::Num => "typr_coerce_num",
                    CoercionBase::Bool => "typr_coerce_bool",
                    CoercionBase::Char => unreachable!(),
                };
                lines.push(format!(
                    "  if (!is.null({read}) && !is.na({read}[1])) x[[\"{}\"]] <- typr_coerce_each({read}, {}, \"{}\", \"{}\")",
                    name, helper, escape_r_string_content(type_name), name
                ));
                return;
            }
        }
    }

    let mut visited = HashSet::new();
    if let Some(base) = coercion_base(context, typ, &mut visited) {
        let helper = match base {
            CoercionBase::Int => "typr_coerce_int",
            CoercionBase::Num => "typr_coerce_num",
            CoercionBase::Bool => "typr_coerce_bool",
            CoercionBase::Char => return,
        };
        lines.push(format!(
            "  if (!is.null({read}) && !is.na({read}[1])) x[[\"{}\"]] <- {}({read}, \"{}\", \"{}\")",
            name,
            helper,
            escape_r_string_content(type_name),
            name
        ));
    }
}

/// The value under check: how R reads it and how messages name it.
#[derive(Clone)]
struct Target {
    accessor: String,
    /// `adresse$ville` for a nested field.
    path: String,
    /// The type includes `na`.
    nullable: bool,
    /// The value is a whole data frame column, not a single field value.
    in_column: bool,
    /// The value is the atomic vector behind an array.
    in_array: bool,
}

struct Checker<'a> {
    context: &'a Context,
    type_name: &'a str,
    column: bool,
    /// Aliases being expanded, to stop on recursive types.
    expanding: HashSet<String>,
    loops: usize,
}

impl Checker<'_> {
    /// Where a refinement violation happens. Not a source position: that
    /// would write the build machine's paths into the generated package.
    fn location(&self) -> String {
        format!("validate_{}", self.type_name)
    }

    /// `Validation failed for type T: field 'f'`, without the quotes.
    fn what(&self, target: &Target) -> String {
        if target.path.is_empty() {
            format!("Validation failed for type {}: value", self.type_name)
        } else {
            let kind = if self.column { "column" } else { "field" };
            format!(
                "Validation failed for type {}: {} '{}'",
                self.type_name, kind, target.path
            )
        }
    }

    fn fail_unless(&self, condition: &str, target: &Target, message: &str) -> String {
        let text = escape_r_string_content(&format!("{} {}", self.what(target), message));
        let actual = format!("class({})[1]", target.accessor);
        format!(
            "if (!{condition}) typr_fail(\"{}\", \"{}\", \"wrong_class\", \"{}\", {}, \"{}\")",
            escape_r_string_content(self.type_name),
            escape_r_string_content(&target.path),
            escape_r_string_content(message.trim_start_matches("must be of class ")),
            actual,
            text
        )
    }

    fn check(&mut self, typ: &Type, target: &Target, out: &mut Vec<String>) {
        match typ {
            Type::Alias(name, params, _, _) => self.check_alias(name, params, target, out),
            Type::Integer(Tint::Unknown, _) => self.check_atomic("integer", target, out),
            Type::Number(Tnum::Unknown, _) => self.check_atomic("numeric", target, out),
            Type::Char(Tchar::Unknown, _) => self.check_atomic("character", target, out),
            Type::Boolean(Tbool::Unknown, _) => self.check_atomic("logical", target, out),
            Type::Integer(..) | Type::Number(..) | Type::Char(..) | Type::Boolean(..) => {
                self.check_literals(std::slice::from_ref(typ), target, out)
            }
            Type::Record(fields, _) => self.check_record(fields, target, out),
            Type::Exact(inner, _) => self.check(inner, target, out),
            Type::Vec(kind, _, elem, _) if !matches!(kind, VecType::DataFrame) => {
                self.check_array(typ, elem, target, out)
            }
            Type::Operator(TypeOperator::Union, ..) => self.check_union(typ, target, out),
            Type::Operator(TypeOperator::Intersection, ..) => match facets::record_facet(self.context, typ) {
                Some(fields) => self.check_record(&fields, target, out),
                None => {
                    // A length refinement folds into the array type, any
                    // other one gives a `Refined`.
                    let reduced = reduce_type(self.context, typ);
                    if matches!(reduced, Type::Refined(..) | Type::Vec(..)) {
                        self.check(&reduced, target, out)
                    }
                }
            },
            Type::Refined(base, set, _) => {
                // A refinement on an array column bears on each of its
                // elements, like the column's own type.
                if target.in_column && matches!(**base, Type::Vec(..)) {
                    self.check_each(target, out, |checker, element, lines| {
                        checker.check(typ, element, lines)
                    });
                    return;
                }
                self.check(base, target, out);
                let value = if matches!(**base, Type::Vec(..)) {
                    format!("typr_unwrap({})", target.accessor)
                } else {
                    target.accessor.clone()
                };
                let call = wrap_set(value, set, &self.location());
                out.push(self.refinement_check(target, call, set));
            }
            _ => {}
        }
    }

    fn refinement_check(&self, target: &Target, call: String, set: &RefinementSet) -> String {
        let expected = set
            .to_string()
            .split(" & ")
            .map(|part| {
                part.strip_prefix('(')
                    .and_then(|part| part.strip_suffix(')'))
                    .unwrap_or(part)
            })
            .collect::<Vec<_>>()
            .join(" & ");
        format!(
            "typr_check_refinement(\"{}\", \"{}\", \"{}\", {}, {call}, {})",
            escape_r_string_content(self.type_name),
            escape_r_string_content(&target.path),
            expected,
            escape_r_string(&self.what(target)),
            target.accessor
        )
    }

    fn check_atomic(&self, class: &str, target: &Target, out: &mut Vec<String>) {
        let x = &target.accessor;
        // A whole number read from JSON is an R integer, and is a valid `num`.
        let condition = if class == "numeric" {
            format!("is.numeric({x})")
        } else if class == "integer" && target.in_array {
            // Like array alias validators: whole doubles are integers.
            format!("(is.integer({x}) || (is.numeric({x}) && all({x} == trunc({x}), na.rm = TRUE)))")
        } else {
            format!("inherits({x}, \"{class}\")")
        };
        out.push(self.fail_unless(&condition, target, &format!("must be of class {class}")));
        if !target.nullable {
            let text = escape_r_string(&format!("{} must not contain NA", self.what(target)));
            out.push(format!(
                "if (anyNA({x})) typr_fail(\"{}\", \"{}\", \"na\", \"{}\", \"NA\", {text})",
                escape_r_string_content(self.type_name),
                escape_r_string_content(&target.path),
                escape_r_string_content(class)
            ));
        }
    }

    /// `"a"`, `"a" | "b"`, `1 | 2`: all of the same base type.
    fn check_literals(&self, members: &[Type], target: &Target, out: &mut Vec<String>) {
        let mut class = "";
        let mut values = Vec::new();
        for member in members {
            let (member_class, value) = match member {
                Type::Char(Tchar::Val(s), _) => ("character", escape_r_string(s)),
                Type::Integer(Tint::Val(i), _) => ("integer", format!("{i}L")),
                Type::Number(Tnum::Val(v), _) => ("numeric", v.to_string()),
                Type::Boolean(Tbool::Val(b), _) => ("logical", b.to_string().to_uppercase()),
                _ => return,
            };
            if !class.is_empty() && class != member_class {
                return;
            }
            class = member_class;
            values.push(value);
        }
        values.sort();
        self.check_atomic(class, target, out);
        out.push(format!(
            "typr_check_enum(\"{}\", \"{}\", {}, c({}), {})",
            escape_r_string_content(self.type_name),
            escape_r_string_content(&target.path),
            target.accessor,
            values.join(", "),
            escape_r_string(&self.what(target))
        ));
    }

    fn check_union(&mut self, typ: &Type, target: &Target, out: &mut Vec<String>) {
        // The aliases looked through count as being expanded: `type Node <-
        // list{ next: Node | null }` would be unrolled forever otherwise.
        let mut seen = self.expanding.clone();
        let mut members = Vec::new();
        self.flatten_members(typ, &mut seen, &mut members);
        let outer = std::mem::replace(&mut self.expanding, seen);
        self.check_members(typ, members, target, out);
        self.expanding = outer;
    }

    fn check_members(&mut self, typ: &Type, mut members: Vec<Type>, target: &Target, out: &mut Vec<String>) {
        let has_na = members.iter().any(|m| matches!(m, Type::NA(_)));
        let has_null = members.iter().any(|m| matches!(m, Type::Null(_)));
        members.retain(|m| !matches!(m, Type::NA(_) | Type::Null(_)));

        if (has_na || has_null) && !members.is_empty() {
            let rest = members
                .into_iter()
                .reduce(|a, b| Type::Operator(TypeOperator::Union, Box::new(a), Box::new(b), typ.get_help_data()))
                .expect("members is not empty");
            self.loops += 1;
            let local = format!("v{}", self.loops);
            let present = Target {
                accessor: local.clone(),
                nullable: target.nullable || has_na,
                ..target.clone()
            };
            let mut lines = Vec::new();
            self.check(&rest, &present, &mut lines);
            if !lines.is_empty() {
                let source = if has_na {
                    format!("typr_present({})", target.accessor)
                } else {
                    target.accessor.clone()
                };
                out.push(format!("{local} <- {source}"));
                push_block(out, &format!("if (!is.null({local}))"), lines);
            }
            return;
        }

        // Literals, possibly absorbed by their own base type (`char | "a"`).
        let base = members.iter().find(|m| {
            matches!(
                m,
                Type::Integer(Tint::Unknown, _)
                    | Type::Number(Tnum::Unknown, _)
                    | Type::Char(Tchar::Unknown, _)
                    | Type::Boolean(Tbool::Unknown, _)
            )
        });
        match base {
            Some(base) if members.iter().all(|m| same_base(m, base)) => {
                let base = base.clone();
                self.check(&base, target, out)
            }
            Some(_) => {}
            None => self.check_literals(&members, target, out),
        }
    }

    /// The members of a union, looking through the aliases among them.
    fn flatten_members(&self, typ: &Type, seen: &mut HashSet<String>, out: &mut Vec<Type>) {
        for member in flatten_operator_union(typ) {
            match &member {
                Type::Alias(name, params, _, _) if seen.insert(name.clone()) => match self.resolve(name, params) {
                    Some(target) => self.flatten_members(&target, seen, out),
                    None => out.push(member),
                },
                _ => out.push(member),
            }
        }
    }

    fn resolve(&self, name: &str, params: &[Type]) -> Option<Type> {
        resolve_alias(self.context, name, params)
    }

    fn check_alias(&mut self, name: &str, params: &[Type], target: &Target, out: &mut Vec<String>) {
        if self.expanding.contains(name) {
            return;
        }
        let definition = self.resolve(name, params).or_else(|| match name {
            "Integer" => Some(Type::Integer(Tint::Unknown, Default::default())),
            "Number" => Some(Type::Number(Tnum::Unknown, Default::default())),
            "Character" => Some(Type::Char(Tchar::Unknown, Default::default())),
            "Boolean" => Some(Type::Boolean(Tbool::Unknown, Default::default())),
            _ => None,
        });
        if let Some(definition) = definition {
            self.expanding.insert(name.to_string());
            self.check(&definition, target, out);
            self.expanding.remove(name);
        }
    }

    fn check_record(&mut self, fields: &HashSet<ArgumentType>, target: &Target, out: &mut Vec<String>) {
        let mut sorted: Vec<&ArgumentType> = fields.iter().collect();
        sorted.sort_by_key(|f| f.get_argument_str());
        // A column holds either a nested data frame, checked as a whole, or a
        // list of records: `typr_elements` covers both.
        if target.in_column {
            self.check_each(target, out, |checker, element, lines| {
                checker.check_record_fields(&sorted, element, lines)
            });
        } else {
            self.check_record_fields(&sorted, target, out);
        }
    }

    fn check_record_fields(&mut self, fields: &[&ArgumentType], target: &Target, out: &mut Vec<String>) {
        let quoted = fields
            .iter()
            .map(|f| format!("\"{}\"", r_name_string(&f.get_argument_str())))
            .collect::<Vec<_>>()
            .join(", ");
        out.push(format!(
            "typr_check_fields({}, c({}), {})",
            target.accessor,
            quoted,
            escape_r_string(&self.what(target))
        ));
        for field in fields {
            let name = r_name_string(&field.get_argument_str());
            let nested = Target {
                accessor: format!("{}[[\"{name}\"]]", target.accessor),
                path: format!("{}${name}", target.path),
                nullable: false,
                in_column: false,
                in_array: false,
            };
            self.check(&field.body_type(), &nested, out);
        }
    }

    fn check_array(&mut self, array: &Type, elem: &Type, target: &Target, out: &mut Vec<String>) {
        if target.in_column {
            self.check_each(target, out, |checker, element, lines| {
                checker.check_array(array, elem, element, lines)
            });
            return;
        }
        // `[3, int]`, `[int] & length(> 0)`: the length is part of the type.
        let lengths = array.refinements_of();
        if !lengths.is_trivial() {
            let value = format!("typr_unwrap({})", target.accessor);
            let call = wrap_set(value, &lengths, &self.location());
            out.push(self.refinement_check(target, call, &lengths));
        }
        self.loops += 1;
        let local = format!("v{}", self.loops);
        let element = Target {
            accessor: local.clone(),
            nullable: false,
            in_column: false,
            in_array: self.is_atomic(elem, &mut HashSet::new()),
            ..target.clone()
        };
        let mut lines = Vec::new();
        if element.in_array {
            self.check(elem, &element, &mut lines);
            if !lines.is_empty() {
                out.push(format!("{local} <- typr_atomic({})", target.accessor));
                // An empty JSON array is an empty list, of no particular class.
                push_block(out, &format!("if (length({local}) > 0)"), lines);
            }
        } else {
            self.check(elem, &element, &mut lines);
            if !lines.is_empty() {
                push_block(
                    out,
                    &format!("for ({local} in typr_elements({}))", target.accessor),
                    lines,
                );
            }
        }
    }

    /// Whether the elements of an array of `typ` form an atomic R vector.
    fn is_atomic(&self, typ: &Type, seen: &mut HashSet<String>) -> bool {
        match typ {
            Type::Integer(..) | Type::Number(..) | Type::Char(..) | Type::Boolean(..) => true,
            Type::NA(_) | Type::Null(_) => true,
            Type::Refined(base, _, _) => self.is_atomic(base, seen),
            Type::Operator(TypeOperator::Union | TypeOperator::Intersection, left, right, _) => {
                self.is_atomic(left, seen) && (matches!(**right, Type::Property(..)) || self.is_atomic(right, seen))
            }
            Type::Alias(name, params, _, _) if seen.insert(name.clone()) => self
                .resolve(name, params)
                .is_some_and(|target| self.is_atomic(&target, seen)),
            _ => false,
        }
    }

    /// Checks each value held by a column.
    fn check_each(
        &mut self,
        target: &Target,
        out: &mut Vec<String>,
        body: impl FnOnce(&mut Self, &Target, &mut Vec<String>),
    ) {
        self.loops += 1;
        let local = format!("v{}", self.loops);
        let element = Target {
            accessor: local.clone(),
            in_column: false,
            ..target.clone()
        };
        let mut lines = Vec::new();
        body(self, &element, &mut lines);
        if !lines.is_empty() {
            push_block(
                out,
                &format!("for ({local} in typr_elements({}))", target.accessor),
                lines,
            );
        }
    }
}

fn same_base(a: &Type, b: &Type) -> bool {
    std::mem::discriminant(a) == std::mem::discriminant(b)
}

fn push_block(out: &mut Vec<String>, head: &str, lines: Vec<String>) {
    out.push(format!("{head} {{"));
    out.extend(lines.into_iter().map(|l| format!("  {l}")));
    out.push("}".to_string());
}
