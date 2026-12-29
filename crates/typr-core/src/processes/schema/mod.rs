//! Export of a program's type declarations as a versioned JSON schema
//! (`typr schema`, decision 0040).
//!
//! Built from the aliases of the typed context, before the erasure the IR and
//! the generated R perform: refinements, literal unions and nesting are kept.
//! `#!` lines above a declaration are copied verbatim into `meta`; they are
//! metadata and never types (decision 0041). The `#! gen` lines are checked by
//! [`gen_annotations`], which only warns.

pub mod edge_cases;
pub mod gen_annotations;

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::language::use_lang::UseSelector;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::refinement::{Bound, Interval, Measure, RefinementSet};
use crate::components::r#type::tbool::Tbool;
use crate::components::r#type::tchar::Tchar;
use crate::components::r#type::tint::Tint;
use crate::components::r#type::tnumber::Tnum;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use crate::processes::transpiling::validators::resolve_alias;
use crate::processes::type_checking::facets;
use crate::processes::type_checking::type_comparison::reduce_type;
use serde::ser::SerializeMap;
use serde::{Serialize, Serializer};
use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};

/// Bumped whenever a consumer of the JSON could break.
pub const SCHEMA_VERSION: u32 = 2;

/// A JSON object that keeps its insertion order (declaration order).
#[derive(Debug, Clone, PartialEq)]
pub struct Ordered<T>(pub Vec<(String, T)>);

impl<T> Ordered<T> {
    pub fn get(&self, key: &str) -> Option<&T> {
        self.0.iter().find(|(k, _)| k == key).map(|(_, v)| v)
    }

    pub fn keys(&self) -> impl Iterator<Item = &str> {
        self.0.iter().map(|(k, _)| k.as_str())
    }
}

impl<T: Serialize> Serialize for Ordered<T> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut map = serializer.serialize_map(Some(self.0.len()))?;
        for (key, value) in &self.0 {
            map.serialize_entry(key, value)?;
        }
        map.end()
    }
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Schema {
    pub version: u32,
    /// Declared types, in declaration order, followed by the imported types
    /// they refer to. A type declared in a module is keyed `module::Name`.
    pub types: Ordered<Declaration>,
    pub generator: Generator,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Generator {
    pub compiler: String,
    pub schema_version: u32,
    pub sources: String,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Declaration {
    /// `record`, `dataframe` or `alias` (any other type).
    pub kind: &'static str,
    /// Names of the type parameters of a generic declaration.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub generics: Vec<String>,
    /// For a `record` or a `dataframe`, the `type` key is left out: `kind`
    /// already says it.
    #[serde(flatten)]
    pub node: Node,
    /// `#!` lines above the declaration, grouped by their first word, in
    /// source order: `{"gen": ["qte: poisson(lambda = 3)"]}`.
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    pub meta: BTreeMap<String, Vec<String>>,
    pub exported: bool,
    pub package: Option<String>,
    pub generated: Generated,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Generated {
    pub constructor: Option<String>,
    pub validator: Option<String>,
    pub coercer: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Default, Serialize)]
pub struct Node {
    /// `int`, `num`, `char`, `bool`, `na`, `null`, `ref`, `array`, `record`,
    /// `dataframe`, `union`, `tag`, `generic` or `opaque` (no data shape:
    /// functions, interfaces…).
    #[serde(rename = "type", skip_serializing_if = "str::is_empty")]
    pub type_: &'static str,
    /// Referenced type (`ref`), tag (`tag`) or generic name (`generic`).
    #[serde(skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    /// The permitted literals, in declaration order.
    #[serde(rename = "enum", skip_serializing_if = "Option::is_none")]
    pub values: Option<Vec<Literal>>,
    /// Element of an `array`, payload of a `tag`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub of: Option<Box<Node>>,
    /// Fields of a `record`, columns of a `dataframe`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub fields: Option<Ordered<Node>>,
    /// Members of a `union` that is not a set of literals.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub variants: Option<Vec<Node>>,
    /// One interval per measure (decision 0031).
    #[serde(skip_serializing_if = "Option::is_none")]
    pub refine: Option<Refine>,
    /// The value may be `na`.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub na: bool,
    /// The value may be `null`.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub null: bool,
    /// An `exact` record or data frame: no extra field.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub exact: bool,
    /// Source form of an `opaque` type, for the reader only.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub repr: Option<String>,
    /// True when the field or type includes `na`.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub optional: bool,
}

#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(untagged)]
pub enum Literal {
    Int(i64),
    Num(f64),
    Char(String),
    Bool(bool),
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Refine {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub value: Option<Range>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub length: Option<Range>,
}

/// An interval; a `null` end is unbounded and has no `_open` flag.
#[derive(Debug, Clone, PartialEq, Serialize)]
pub struct Range {
    pub lo: Option<Literal>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub lo_open: Option<bool>,
    pub hi: Option<Literal>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hi_open: Option<bool>,
}

impl From<Interval> for Range {
    fn from(interval: Interval) -> Self {
        let end = |bound: Bound| match bound {
            Bound::Unbounded => (None, None),
            Bound::Open(n) => (Some(number(n.get())), Some(true)),
            Bound::Closed(n) => (Some(number(n.get())), Some(false)),
        };
        let (lo, lo_open) = end(interval.lo());
        let (hi, hi_open) = end(interval.hi());
        Range {
            lo,
            lo_open,
            hi,
            hi_open,
        }
    }
}

/// `0` rather than `0.0` for a whole bound.
fn number(n: f64) -> Literal {
    if n.fract() == 0.0 && n.abs() < 9.0e15 {
        Literal::Int(n as i64)
    } else {
        Literal::Num(n)
    }
}

/// The schema of every type declared in `program`, `context` being the one its
/// type checking returned.
pub fn export_schema(context: &Context, program: &Lang) -> Schema {
    export_with_annotations(context, program).0
}

/// [`export_schema`], with the `#!` lines of each declaration and their position.
fn export_with_annotations(context: &Context, program: &Lang) -> (Schema, Vec<(String, Vec<Annotation>)>) {
    let mut declared = Vec::new();
    collect_declarations(program, context, &[], &mut declared);
    let keys: HashSet<String> = declared.iter().map(|d| d.key()).collect();

    let mut imports = HashMap::new();
    collect_imports(program, &[], &keys, &mut imports);
    let mut exporter = Exporter {
        keys,
        imports,
        pending: VecDeque::new(),
    };
    let mut types: Vec<(String, Declaration)> = Vec::new();
    let mut lines = Vec::new();
    for found in &declared {
        let scope = Scope {
            context: found.context,
            modules: &found.modules,
        };
        let annotations = annotation_lines(found.help_data);
        let meta = grouped(&annotations);
        let coercer = meta.contains_key("coerce").then(|| format!("coerce_{}", found.name));
        lines.push((found.key(), annotations));
        let mut declaration = exporter.declaration(&scope, found.target, found.generics.clone(), meta);
        declaration.exported = found.is_public;
        declaration.generated = Generated {
            constructor: found.is_public.then(|| found.name.clone()),
            validator: found.is_public.then(|| format!("validate_{}", found.name)),
            coercer,
        };
        types.push((found.key(), declaration));
    }
    // Imported types the declarations refer to: they must be in the export for
    // every `ref` to resolve.
    while let Some((name, definition, context)) = exporter.pending.pop_front() {
        if types.iter().any(|(key, _)| *key == name) {
            continue;
        }
        let scope = Scope {
            context: &context,
            modules: &[],
        };
        let declaration = exporter.declaration(&scope, &definition, Vec::new(), BTreeMap::new());
        types.push((name, declaration));
    }
    let schema = Schema {
        version: SCHEMA_VERSION,
        types: Ordered(types),
        generator: Generator {
            compiler: env!("CARGO_PKG_VERSION").to_string(),
            schema_version: SCHEMA_VERSION,
            sources: "sha256:".to_string(),
        },
    };
    (schema, lines)
}

struct Found<'a> {
    modules: Vec<String>,
    name: String,
    is_public: bool,
    generics: Vec<String>,
    target: &'a Type,
    help_data: &'a HelpData,
    context: &'a Context,
}

impl Found<'_> {
    fn key(&self) -> String {
        qualified(&self.modules, &self.name)
    }
}

fn qualified(modules: &[String], name: &str) -> String {
    modules
        .iter()
        .map(String::as_str)
        .chain([name])
        .collect::<Vec<_>>()
        .join("::")
}

fn collect_declarations<'a>(lang: &'a Lang, context: &'a Context, modules: &[String], out: &mut Vec<Found<'a>>) {
    match lang {
        Lang::Lines { value, .. } => {
            for line in value {
                collect_declarations(line, context, modules, out);
            }
        }
        Lang::Module { name, body, .. } => {
            let inner = context.get_module_inner_context(name).unwrap_or(context);
            let mut path = modules.to_vec();
            path.push(name.clone());
            for member in body {
                collect_declarations(member, inner, &path, out);
            }
        }
        Lang::Alias {
            identifier,
            parameters,
            target_type,
            is_public,
            help_data,
            ..
        } => {
            let Ok(var) = Var::try_from(identifier) else {
                return;
            };
            out.push(Found {
                modules: modules.to_vec(),
                name: var.get_name(),
                is_public: *is_public,
                generics: parameters
                    .iter()
                    .filter_map(|p| match p {
                        Type::Generic(name, _) | Type::IndexGen(name, _) | Type::LabelGen(name, _) => {
                            Some(name.clone())
                        }
                        _ => None,
                    })
                    .collect(),
                target: target_type,
                help_data,
                context,
            });
        }
        _ => {}
    }
}

/// Records the declared types each `use` brings into scope, so a reference to
/// one points at its declaration instead of exporting it twice.
fn collect_imports(lang: &Lang, modules: &[String], keys: &HashSet<String>, out: &mut HashMap<String, String>) {
    match lang {
        Lang::Lines { value, .. } => {
            for line in value {
                collect_imports(line, modules, keys, out);
            }
        }
        Lang::Module { name, body, .. } => {
            let mut path = modules.to_vec();
            path.push(name.clone());
            for member in body {
                collect_imports(member, &path, keys, out);
            }
        }
        Lang::UseModule {
            module_path, selector, ..
        } => {
            // The module path is read from the closest enclosing scope.
            for depth in (0..=modules.len()).rev() {
                let mut source = modules[..depth].to_vec();
                source.extend(module_path.iter().cloned());
                let prefix = format!("{}::", source.join("::"));
                let found: Vec<(String, String)> = match selector {
                    UseSelector::Wildcard => keys
                        .iter()
                        .filter_map(|key| {
                            let name = key.strip_prefix(&prefix)?;
                            (!name.contains("::")).then(|| (name.to_string(), key.clone()))
                        })
                        .collect(),
                    UseSelector::Items(items) => items
                        .iter()
                        .filter_map(|item| {
                            let key = format!("{prefix}{}", item.name);
                            let local = item.alias.as_ref().unwrap_or(&item.name);
                            keys.contains(&key).then(|| (local.clone(), key))
                        })
                        .collect(),
                };
                if !found.is_empty() {
                    for (local, key) in found {
                        out.insert(qualified(modules, &local), key);
                    }
                    break;
                }
            }
        }
        _ => {}
    }
}

/// One `#!` line: its first word, the rest, and where it is.
#[derive(Debug, Clone)]
struct Annotation {
    key: String,
    value: String,
    site: HelpData,
}

/// The `#!` lines above a declaration, in source order, with only blank lines,
/// comments and decorators (`@pub`) between them and it.
fn annotation_lines(help_data: &HelpData) -> Vec<Annotation> {
    let Some((file, source)) = help_data.get_file_data() else {
        return Vec::new();
    };
    let Some(before) = source.get(..help_data.get_offset()) else {
        return Vec::new();
    };
    // Drop the start of the declaration's own line (`type `, `@pub type `).
    let mut end = before.rfind('\n').unwrap_or(0);
    let mut found = Vec::new();
    while end > 0 {
        let start = before[..end].rfind('\n').map_or(0, |newline| newline + 1);
        let raw = &before[start..end];
        let line = raw.trim();
        if let Some(annotation) = line.strip_prefix("#!") {
            let from = start + raw.len() - raw.trim_start().len();
            let annotation = annotation.trim();
            let (key, value) = annotation
                .split_once(|c: char| c.is_whitespace() || c == ':')
                .unwrap_or((annotation, ""));
            if !key.is_empty() {
                found.push(Annotation {
                    key: key.to_string(),
                    value: value.trim().trim_start_matches(':').trim().to_string(),
                    site: HelpData::at(file.clone(), from, from + line.len()),
                });
            }
        } else if !(line.is_empty() || line.starts_with('#') || matches!(line, "@pub" | "@export")) {
            break;
        }
        end = start.saturating_sub(1);
    }
    found.reverse();
    found
}

/// The values of the annotations, grouped by their first word.
fn grouped(annotations: &[Annotation]) -> BTreeMap<String, Vec<String>> {
    let mut meta: BTreeMap<String, Vec<String>> = BTreeMap::new();
    for annotation in annotations {
        meta.entry(annotation.key.clone())
            .or_default()
            .push(annotation.value.clone());
    }
    meta
}

/// Where a type is read from.
struct Scope<'a> {
    context: &'a Context,
    modules: &'a [String],
}

struct Exporter {
    /// Keys of the declared types.
    keys: HashSet<String>,
    /// Declared types brought into a scope by `use`: local key to declared key.
    imports: HashMap<String, String>,
    /// Referenced types that no declaration provides: key, definition, scope.
    pending: VecDeque<(String, Type, Context)>,
}

impl Exporter {
    fn declaration(
        &mut self,
        scope: &Scope,
        target: &Type,
        generics: Vec<String>,
        meta: BTreeMap<String, Vec<String>>,
    ) -> Declaration {
        let mut node = self.node(scope, target, &mut HashSet::new());
        let kind = match node.type_ {
            "record" => "record",
            "dataframe" => "dataframe",
            _ => "alias",
        };
        if kind != "alias" {
            node.type_ = "";
        }
        Declaration {
            kind,
            generics,
            node,
            meta,
            exported: false,
            package: None,
            generated: Generated {
                constructor: None,
                validator: None,
                coercer: None,
            },
        }
    }

    /// `expanding` holds the generic aliases being expanded inline.
    fn node(&mut self, scope: &Scope, typ: &Type, expanding: &mut HashSet<String>) -> Node {
        match typ {
            Type::Integer(value, _) => match value {
                Tint::Unknown => leaf("int"),
                Tint::Val(i) => literal("int", Literal::Int((*i).into())),
            },
            Type::Number(value, _) => match value {
                Tnum::Unknown => leaf("num"),
                Tnum::Val(v) => literal("num", Literal::Num(*v)),
            },
            Type::Char(value, _) => match value {
                Tchar::Unknown => leaf("char"),
                Tchar::Val(s) => literal("char", Literal::Char(s.clone())),
            },
            Type::Boolean(value, _) => match value {
                Tbool::Unknown => leaf("bool"),
                Tbool::Val(b) => literal("bool", Literal::Bool(*b)),
            },
            Type::NA(_) => leaf("na"),
            Type::Null(_) => leaf("null"),
            Type::Generic(name, _) => named("generic", name),
            Type::Tag(name, payload, _) => Node {
                of: (!matches!(**payload, Type::Empty(_))).then(|| Box::new(self.node(scope, payload, expanding))),
                ..named("tag", name)
            },
            Type::Alias(name, params, _, _) => self.alias(scope, typ, name, params, expanding),
            Type::Record(fields, _) => self.record("record", scope, fields.iter(), expanding),
            Type::Exact(inner, _) => Node {
                exact: true,
                ..self.node(scope, inner, expanding)
            },
            Type::Vec(VecType::DataFrame, _, columns, _) => {
                let Some(fields) = facets::record_facet(scope.context, columns) else {
                    return opaque(typ);
                };
                Node {
                    refine: refine(&typ.refinements_of()),
                    ..self.record("dataframe", scope, fields.iter(), expanding)
                }
            }
            Type::Vec(_, _, element, _) => Node {
                of: Some(Box::new(self.node(scope, element, expanding))),
                refine: refine(&typ.refinements_of()),
                ..leaf("array")
            },
            Type::Refined(base, set, _) => {
                let mut node = self.node(scope, base, expanding);
                let own = match &node.refine {
                    // `[int] & length(> 0)` may keep a length on both sides.
                    Some(_) => base.refinements_of().meet(set),
                    None => set.clone(),
                };
                node.refine = refine(&own);
                node
            }
            Type::Operator(TypeOperator::Union, ..) => self.union(scope, typ, expanding),
            Type::Operator(TypeOperator::Intersection, ..) => match facets::record_facet(scope.context, typ) {
                Some(fields) => self.record("record", scope, fields.iter(), expanding),
                None => match reduce_type(scope.context, typ) {
                    reduced @ (Type::Refined(..) | Type::Vec(..)) => self.node(scope, &reduced, expanding),
                    _ => opaque(typ),
                },
            },
            _ => opaque(typ),
        }
    }

    fn record<'a>(
        &mut self,
        type_: &'static str,
        scope: &Scope,
        fields: impl Iterator<Item = &'a ArgumentType>,
        expanding: &mut HashSet<String>,
    ) -> Node {
        // Records are sets: recover the declaration order from the positions.
        let mut sorted: Vec<&ArgumentType> = fields.collect();
        sorted.sort_by_cached_key(|f| {
            let position = f.0.get_help_data();
            (position.get_file_name(), position.get_offset(), f.get_argument_str())
        });
        let fields = sorted
            .into_iter()
            .map(|f| (f.get_argument_str(), self.node(scope, &f.body_type(), expanding)))
            .collect();
        Node {
            fields: Some(Ordered(fields)),
            ..leaf(type_)
        }
    }

    fn alias(
        &mut self,
        scope: &Scope,
        typ: &Type,
        name: &str,
        params: &[Type],
        expanding: &mut HashSet<String>,
    ) -> Node {
        let definition = resolve_alias(scope.context, name, params);
        // The closest declaration visible from the current module.
        let declared = (0..=scope.modules.len()).rev().find_map(|depth| {
            let key = qualified(&scope.modules[..depth], name);
            if self.keys.contains(&key) {
                Some(key)
            } else {
                self.imports.get(&key).cloned()
            }
        });
        if params.is_empty() {
            if let Some(key) = declared {
                return named("ref", &key);
            }
        }
        let Some(definition) = definition else {
            return match name {
                "Integer" => leaf("int"),
                "Number" => leaf("num"),
                "Character" => leaf("char"),
                "Boolean" => leaf("bool"),
                _ => opaque(typ),
            };
        };
        if params.is_empty() {
            self.pending
                .push_back((name.to_string(), definition, scope.context.clone()));
            return named("ref", name);
        }
        // A generic alias is expanded with its arguments.
        if !expanding.insert(name.to_string()) {
            return opaque(typ);
        }
        let node = self.node(scope, &definition, expanding);
        expanding.remove(name);
        node
    }

    fn union(&mut self, scope: &Scope, typ: &Type, expanding: &mut HashSet<String>) -> Node {
        let mut members = Vec::new();
        union_members(typ, &mut members);
        let na = members.iter().any(|m| matches!(m, Type::NA(_)));
        let null = members.iter().any(|m| matches!(m, Type::Null(_)));
        members.retain(|m| !matches!(m, Type::NA(_) | Type::Null(_)));

        let mut node = match members.as_slice() {
            [] if na => {
                return Node {
                    null,
                    optional: true,
                    ..leaf("na")
                }
            }
            [] => return leaf("null"),
            [only] => self.node(scope, only, expanding),
            _ => {
                let nodes: Vec<Node> = members.iter().map(|m| self.node(scope, m, expanding)).collect();
                match literals(scope, &members, &mut HashSet::new()) {
                    Some(node) => node,
                    None => Node {
                        variants: Some(nodes),
                        ..leaf("union")
                    },
                }
            }
        };
        node.na |= na;
        node.null |= null;
        node.optional |= na;
        node
    }
}

/// The members of a union, left to right: the order of the declaration.
fn union_members<'a>(typ: &'a Type, out: &mut Vec<&'a Type>) {
    match typ {
        Type::Operator(TypeOperator::Union, left, right, _) => {
            union_members(left, out);
            union_members(right, out);
        }
        member => out.push(member),
    }
}

/// `"a" | "b"` as one node, looking through aliases; a base type absorbs its
/// own literals (`char | "a"`). `None` for any other union.
fn literals(scope: &Scope, members: &[&Type], seen: &mut HashSet<String>) -> Option<Node> {
    let mut class = "";
    let mut values = Vec::new();
    let mut absorbed = false;
    let mut na = false;
    let mut null = false;
    let mut queue: VecDeque<Type> = members.iter().map(|m| (*m).clone()).collect();
    while let Some(member) = queue.pop_front() {
        let (member_class, value) = match &member {
            Type::Char(Tchar::Val(s), _) => ("char", Some(Literal::Char(s.clone()))),
            Type::Integer(Tint::Val(i), _) => ("int", Some(Literal::Int((*i).into()))),
            Type::Number(Tnum::Val(v), _) => ("num", Some(Literal::Num(*v))),
            Type::Boolean(Tbool::Val(b), _) => ("bool", Some(Literal::Bool(*b))),
            Type::Char(Tchar::Unknown, _) => ("char", None),
            Type::Integer(Tint::Unknown, _) => ("int", None),
            Type::Number(Tnum::Unknown, _) => ("num", None),
            Type::Boolean(Tbool::Unknown, _) => ("bool", None),
            Type::NA(_) => {
                na = true;
                continue;
            }
            Type::Null(_) => {
                null = true;
                continue;
            }
            Type::Operator(TypeOperator::Union, ..) => {
                let mut inner = Vec::new();
                union_members(&member, &mut inner);
                for (i, m) in inner.into_iter().enumerate() {
                    queue.insert(i, m.clone());
                }
                continue;
            }
            Type::Alias(name, params, _, _) if seen.insert(name.clone()) => {
                queue.push_front(resolve_alias(scope.context, name, params)?);
                continue;
            }
            _ => return None,
        };
        if !class.is_empty() && class != member_class {
            return None;
        }
        class = member_class;
        match value {
            Some(value) if !values.contains(&value) => values.push(value),
            Some(_) => {}
            None => absorbed = true,
        }
    }
    if class.is_empty() {
        return None;
    }
    Some(Node {
        values: (!absorbed).then_some(values),
        na,
        null,
        ..leaf(class)
    })
}

fn refine(set: &RefinementSet) -> Option<Refine> {
    let value = set.get(Measure::Value).map(|iv| Range::from(*iv));
    let length = set.get(Measure::Length).map(|iv| Range::from(*iv));
    (value.is_some() || length.is_some()).then_some(Refine { value, length })
}

fn leaf(type_: &'static str) -> Node {
    Node {
        type_,
        ..Node::default()
    }
}

fn named(type_: &'static str, name: &str) -> Node {
    Node {
        name: Some(name.to_string()),
        ..leaf(type_)
    }
}

fn literal(type_: &'static str, value: Literal) -> Node {
    Node {
        values: Some(vec![value]),
        ..leaf(type_)
    }
}

fn opaque(typ: &Type) -> Node {
    Node {
        repr: Some(typ.pretty()),
        ..leaf("opaque")
    }
}
