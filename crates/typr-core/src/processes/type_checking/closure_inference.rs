//! Types of unannotated closure parameters, inferred from the operators of the
//! body (rfcs/0051-operator-interfaces.md).
//!
//! `{ a + b }` is `(Add@A, Add@A) -> Add@A`: both operands of an arithmetic
//! operator share one type, bounded by the operator's interface. Several
//! operators on one parameter combine their interfaces (`{ a * a + b }` is
//! bounded by `Add & Mul`). When an operand has a known type, that type
//! replaces the variable (`{ a * 2 }` is `(int) -> int`).
//!
//! A function call teaches the same way when its name has one signature
//! (rfcs/0052-closure-call-inference.md). Otherwise the closure stays *open*:
//! its body is typed again wherever the parameter types are known.
//!
//! Comparisons keep their own, looser rule: they add no bound, and only relate
//! operands an arithmetic operator already constrains. A parameter met by an
//! operand of unknown type stays a plain type variable, unchecked.

use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::type_error::TypeError;
use crate::components::error_message::typr_error::TypRError;
use crate::components::language::operators::Op;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::r#type::argument_type::ArgumentType;
use crate::components::r#type::function_type::FunctionType;
use crate::components::r#type::type_operator::TypeOperator;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::{generate_arg, is_rigid_name, Type};
use crate::processes::parsing::closures::{visit_children, Bound};
use crate::processes::type_checking::facets;
use crate::processes::type_checking::signature_normalization::{self, CallInstance};
use crate::processes::type_checking::type_comparison::reduce_type;
use crate::processes::type_checking::type_context::TypeContext;
use crate::processes::type_checking::typing;
use crate::utils::builder;
use std::collections::{BTreeSet, HashMap};

/// The interface each arithmetic operator belongs to. The interfaces are
/// declared in `configs/std/std_R.ty`; the order is the one bounds print in.
pub const OPERATOR_INTERFACES: [(&str, &str); 5] =
    [("Add", "+"), ("Sub", "-"), ("Mul", "*"), ("Div", "/"), ("Rem", "%%")];

/// Whether `name` is the standard interface of an operator.
pub fn is_operator_interface(name: &str) -> bool {
    OPERATOR_INTERFACES.iter().any(|(interface, _)| *interface == name)
}

/// Whether `error` says that an arithmetic operator does not accept its operands.
pub fn is_operator_error(error: &TypRError) -> bool {
    matches!(error, TypRError::Type(TypeError::NoMatchingSignature(name, ..))
        if OPERATOR_INTERFACES.iter().any(|(_, symbol)| name.trim_matches('`') == *symbol))
}

/// Passes after which inference settles for what it has: each one types the
/// operands with what the previous one learned.
const MAX_PASSES: usize = 4;

/// Position of `op` in `OPERATOR_INTERFACES`.
fn arithmetic(op: &Op) -> Option<usize> {
    let symbol = match op {
        Op::Add(_) => "+",
        Op::Minus(_) => "-",
        Op::Mul(_) => "*",
        Op::Div(_) => "/",
        Op::Modulo(_) => "%%",
        Op::Custom(symbol, _) => symbol,
        _ => return None,
    };
    OPERATOR_INTERFACES.iter().position(|(_, s)| *s == symbol)
}

fn is_comparison(op: &Op) -> bool {
    matches!(
        op,
        Op::Eq(_)
            | Op::NotEq(_)
            | Op::LesserThan(_)
            | Op::GreaterThan(_)
            | Op::LesserOrEqual(_)
            | Op::GreaterOrEqual(_)
    )
}

fn is_boolean(op: &Op) -> bool {
    matches!(op, Op::And(_) | Op::And2(_) | Op::Or(_) | Op::Or2(_))
}

/// The interface of one operator: the standard alias, or the interface written
/// out when that name means something else here (a user type called `Add`).
fn operator_interface(context: &Context, index: usize) -> Type {
    let (name, symbol) = OPERATOR_INTERFACES[index];
    let method = format!("`{symbol}`");
    let alias = Type::Alias(name.to_string(), vec![], false, HelpData::default());
    match reduce_type(context, &alias) {
        Type::Interface(methods, _) if methods.len() == 1 && methods.iter().all(|m| m.get_argument_str() == method) => {
            alias
        }
        _ => {
            let self_type = builder::self_generic_type();
            builder::interface_type(&[(
                method.as_str(),
                builder::function_type(&[self_type.clone(), self_type.clone()], self_type),
            )])
        }
    }
}

/// The operators defined on every vector (`+`: (Vec[#M, T], Vec[#M, T]) ->
/// Vec[#M, T]`), as methods: a vector provides them whatever its length and
/// element type.
pub fn vector_operators(context: &Context) -> Vec<(String, Type)> {
    let self_type = builder::self_generic_type();
    let on_vectors = |t: &Type| {
        matches!(t, Type::Vec(_, _, elem, _) if is_open(elem)) && matches!(t.vec_length(), Some(Type::IndexGen(..)))
    };
    OPERATOR_INTERFACES
        .iter()
        .map(|(_, symbol)| format!("`{symbol}`"))
        .filter(|name| {
            Var::from_name(name).get_functions_from_name(context).iter().any(|f| {
                let params = f.get_param_types();
                let ret = f.get_return_type();
                // `==` ignores the names of generics, the printed form does not.
                params.len() == 2 && on_vectors(&ret) && params.iter().all(|p| p.pretty() == ret.pretty())
            })
        })
        .map(|name| {
            let method = builder::function_type(&[self_type.clone(), self_type.clone()], self_type.clone());
            (name, method)
        })
        .collect()
}

/// `Add & Mul` for the operators `{+, *}`.
fn combined_bound(context: &Context, operators: &BTreeSet<usize>) -> Option<Type> {
    operators
        .iter()
        .map(|i| operator_interface(context, *i))
        .reduce(|left, right| {
            Type::Operator(
                TypeOperator::Intersection,
                Box::new(left),
                Box::new(right),
                HelpData::default(),
            )
        })
}

fn is_open(typ: &Type) -> bool {
    matches!(typ, Type::Generic(name, _) if !is_rigid_name(name))
}

/// Whether `typ` says enough to replace a type variable.
pub fn is_known(typ: &Type) -> bool {
    let mut known = true;
    signature_normalization::visit(typ, &mut |t| {
        known &= !(is_open(t)
            || matches!(
                t,
                Type::Any(_) | Type::Empty(_) | Type::Failed(..) | Type::UnknownFunction(_)
            ))
    });
    known
}

fn mentions(lang: &Lang, names: &Bound) -> bool {
    if let Lang::Variable { name, .. } = lang {
        return names.contains(name);
    }
    let mut found = false;
    visit_children(&mut lang.clone(), &mut Bound::new(), &mut |child, _| {
        found |= mentions(child, names)
    });
    found
}

/// What is known of an expression used as an operand.
#[derive(Clone)]
enum Operand {
    /// Has the type of this parameter.
    Var(usize),
    Known(Type),
    Unknown,
}

/// What the body says of a group of parameters that share one type.
#[derive(Clone, Default)]
struct Class {
    operators: BTreeSet<usize>,
    concrete: Option<Type>,
    /// Met an operand of unknown type: no bound can be promised.
    loose: bool,
}

/// Where an expression sits: the types in scope, and which names are
/// parameters being inferred.
#[derive(Clone)]
struct Scope {
    context: Context,
    params: HashMap<String, usize>,
}

struct Solver {
    /// Union-find over the parameters, nested closures included.
    parent: Vec<usize>,
    classes: Vec<Class>,
    comparisons: Vec<(Operand, Operand)>,
    /// The type each parameter had after the previous pass.
    types: Vec<Type>,
    /// The rigid variables standing for bounded parameters in `types`.
    rigids: HashMap<String, usize>,
}

impl Solver {
    fn new_param(&mut self) -> usize {
        let id = self.parent.len();
        self.parent.push(id);
        self.classes.push(Class::default());
        id
    }

    fn root(&self, mut id: usize) -> usize {
        while self.parent[id] != id {
            id = self.parent[id];
        }
        id
    }

    fn class(&mut self, id: usize) -> &mut Class {
        let root = self.root(id);
        &mut self.classes[root]
    }

    fn union(&mut self, a: usize, b: usize) {
        let (a, b) = (self.root(a), self.root(b));
        if a == b {
            return;
        }
        let (keep, drop) = (a.min(b), a.max(b));
        let dropped = std::mem::take(&mut self.classes[drop]);
        self.parent[drop] = keep;
        let kept = &mut self.classes[keep];
        kept.operators.extend(dropped.operators);
        kept.concrete = kept.concrete.take().or(dropped.concrete);
        kept.loose |= dropped.loose;
    }

    /// The first known type wins; a second, different one is reported when the
    /// body is typed with the result.
    fn bind(&mut self, id: usize, typ: Type) {
        self.class(id).concrete.get_or_insert(typ);
    }

    fn unify(&mut self, left: &Operand, right: &Operand) {
        match (left, right) {
            (Operand::Var(a), Operand::Var(b)) => self.union(*a, *b),
            (Operand::Var(a), Operand::Known(t)) | (Operand::Known(t), Operand::Var(a)) => self.bind(*a, t.clone()),
            (Operand::Var(a), Operand::Unknown) | (Operand::Unknown, Operand::Var(a)) => self.class(*a).loose = true,
            _ => (),
        }
    }

    /// Types `lang` with what the previous pass learned.
    fn type_of(&self, lang: &Lang, scope: &Scope, bound: &Bound) -> Operand {
        if !bound.is_empty() && mentions(lang, bound) {
            return Operand::Unknown;
        }
        let typed = typing(&scope.context, lang);
        if typed.has_errors() {
            return Operand::Unknown;
        }
        if let Type::Generic(name, _) = &typed.value {
            if let Some(id) = self.rigids.get(name).copied().filter(|id| *id < self.parent.len()) {
                return Operand::Var(id);
            }
        }
        if is_known(&typed.value) {
            Operand::Known(typed.value.generalize())
        } else {
            Operand::Unknown
        }
    }

    /// A parameter passed to a function with one signature has the type that
    /// signature declares there.
    fn declared(&mut self, name: &str, arguments: &[Operand], scope: &Scope) {
        let [signature] = &candidates(&scope.context, name, arguments.len())[..] else {
            return;
        };
        if signature.is_variadic() {
            return;
        }
        for (argument, typ) in arguments.iter().zip(signature.get_param_types()) {
            let Operand::Var(id) = argument else {
                continue;
            };
            let has_interface = facets::interface_facet(&scope.context, &reduce_type(&scope.context, &typ)).is_some();
            if is_known(&typ) && !signature_normalization::has_bounded(&typ) && !has_interface {
                self.bind(*id, typ);
            }
        }
    }

    /// Collects the constraints of an expression whose own type is not needed.
    fn visit(&mut self, lang: &mut Lang, scope: &Scope, bound: &mut Bound) {
        match lang {
            Lang::Operator { operator, .. }
                if arithmetic(operator).is_some() || is_comparison(operator) || is_boolean(operator) =>
            {
                self.operand(lang, scope, bound);
            }
            Lang::FunctionApp {
                identifier, arguments, ..
            } => {
                let callee = match identifier.as_ref() {
                    Lang::Variable { name, .. } if !bound.contains(name) && !scope.params.contains_key(name) => {
                        Some(name.clone())
                    }
                    _ => None,
                };
                if callee.is_none() {
                    self.visit(identifier, scope, bound);
                }
                let operands: Vec<Operand> = arguments.iter_mut().map(|a| self.operand(a, scope, bound)).collect();
                if let Some(name) = callee {
                    self.declared(&name, &operands, scope);
                }
            }
            Lang::Lambda { parameters, body, .. } => {
                let mut inner = scope.clone();
                let mut shadowing = bound.clone();
                for (i, parameter) in parameters.iter().enumerate() {
                    let Some(var) = Var::from_language(parameter.clone()) else {
                        continue;
                    };
                    let name = var.get_name();
                    shadowing.remove(&name);
                    let typ = match annotation(parameter) {
                        Some(typ) => {
                            inner.params.remove(&name);
                            typ
                        }
                        None => {
                            let id = self.new_param();
                            inner.params.insert(name, id);
                            self.types.get(id).cloned().unwrap_or_else(|| open_type(i))
                        }
                    };
                    inner.context = inner.context.clone().push_var_type(var, typ, &inner.context);
                }
                self.visit(body, &inner, &mut shadowing);
            }
            _ => visit_children(lang, bound, &mut |child, bound| self.visit(child, scope, bound)),
        }
    }

    /// Collects the constraints of an operand and says what its type is.
    fn operand(&mut self, lang: &mut Lang, scope: &Scope, bound: &mut Bound) -> Operand {
        match lang {
            Lang::Variable { name, .. } if !bound.contains(name) && scope.params.contains_key(name) => {
                return Operand::Var(scope.params[name]);
            }
            Lang::Scope { body, .. } if body.len() == 1 => return self.operand(&mut body[0], scope, bound),
            // A closure is never an operand; its body still constrains.
            Lang::Lambda { .. } => {
                self.visit(lang, scope, bound);
                return Operand::Unknown;
            }
            _ => (),
        }
        let Lang::Operator { operator, rhs, lhs, .. } = lang else {
            self.visit(lang, scope, bound);
            return self.type_of(lang, scope, bound);
        };
        if let Some(index) = arithmetic(operator) {
            let left = self.operand(rhs, scope, bound);
            let right = self.operand(lhs, scope, bound);
            for side in [&left, &right] {
                if let Operand::Var(id) = side {
                    self.class(*id).operators.insert(index);
                }
            }
            self.unify(&left, &right);
            let var = [&left, &right].into_iter().find_map(|side| match side {
                Operand::Var(id) => Some(*id),
                _ => None,
            });
            return match (var, &left, &right) {
                (_, Operand::Unknown, _) | (_, _, Operand::Unknown) => Operand::Unknown,
                // `Money * Money` may be something else than `Money`: once the
                // operands are known, the signature says what the result is.
                (Some(id), ..) if self.class(id).concrete.is_some() => match self.type_of(lang, scope, bound) {
                    Operand::Unknown => Operand::Var(id),
                    typed => typed,
                },
                (Some(id), ..) => Operand::Var(id),
                (None, ..) => self.type_of(lang, scope, bound),
            };
        }
        if is_comparison(operator) {
            let left = self.operand(rhs, scope, bound);
            let right = self.operand(lhs, scope, bound);
            self.comparisons.push((left, right));
            return Operand::Known(builder::boolean_type());
        }
        if is_boolean(operator) {
            for side in [rhs, lhs] {
                if let Operand::Var(id) = self.operand(side, scope, bound) {
                    self.bind(id, builder::boolean_type());
                }
            }
            return Operand::Known(builder::boolean_type());
        }
        self.visit(lang, scope, bound);
        self.type_of(lang, scope, bound)
    }

    /// A parameter known only by its bound can be compared with nothing but its
    /// own type, so a comparison unifies it with the other operand.
    fn settle_comparisons(&mut self) {
        let comparisons = std::mem::take(&mut self.comparisons);
        // Each round that changes something merges or binds a class.
        for _ in 0..=self.parent.len() {
            for (left, right) in &comparisons {
                let bounded = [left, right].into_iter().any(|side| match side {
                    Operand::Var(id) => {
                        let class = self.class(*id);
                        class.concrete.is_none() && !class.operators.is_empty()
                    }
                    _ => false,
                });
                if bounded {
                    self.unify(left, right);
                }
            }
        }
    }

    /// The type of every parameter, and `context` extended with the rigid
    /// variables that stand for the bounded ones.
    fn solution(&mut self, context: &Context) -> (Vec<Type>, Context) {
        let mut context = context.clone();
        self.rigids.clear();
        let mut of_root: HashMap<usize, Type> = HashMap::new();
        let mut types = Vec::with_capacity(self.parent.len());
        for id in 0..self.parent.len() {
            let root = self.root(id);
            let class = &self.classes[root];
            let typ = match (&class.concrete, combined_bound(&context, &class.operators)) {
                (Some(concrete), _) => concrete.clone(),
                (None, Some(bound)) if !class.loose => of_root
                    .entry(root)
                    .or_insert_with(|| {
                        let (name, extended) = context.clone().fresh_rigid_name();
                        context = extended.add_interface_constraint(name.clone(), reduce_type(&context, &bound));
                        self.rigids.insert(name.clone(), root);
                        Type::Generic(name, HelpData::default())
                    })
                    .clone(),
                _ => open_type(id),
            };
            types.push(typ);
        }
        (types, context)
    }
}

/// The type variable of a parameter nothing constrains.
fn open_type(index: usize) -> Type {
    Type::Generic(format!("T{index}"), HelpData::default())
}

fn annotation(parameter: &Lang) -> Option<Type> {
    match parameter {
        Lang::Variable { related_type, .. } if !matches!(related_type, Type::Empty(_)) => Some(related_type.clone()),
        _ => None,
    }
}

fn parts(expr: &Lang) -> (&[Lang], &Lang, &HelpData) {
    match expr {
        Lang::Lambda {
            parameters,
            body,
            help_data,
        } => (parameters, body, help_data),
        _ => unreachable!("closure_inference: called on a non-matching expression"),
    }
}

/// `context` with the closure's parameters in scope.
fn body_context(context: &Context, parameters: &[Lang], types: &[Type]) -> Context {
    let context = parameters.iter().zip(types).fold(context.clone(), |ctx, (param, typ)| {
        match Var::from_language(param.clone()) {
            Some(var) => ctx.clone().push_var_type(var, typ.clone(), &ctx),
            None => ctx,
        }
    });
    // `Self:{ ... }` (generic_constructor.md §4.1): bind `Self` to the
    // closure's first parameter type for the duration of typing its body.
    match types.first() {
        Some(first) => context.set_self_type(Some(first.clone())),
        None => context,
    }
}

fn closure_type(types: &[Type], ret: Type, h: &HelpData) -> Type {
    let arguments = types
        .iter()
        .enumerate()
        .map(|(i, typ)| ArgumentType::new(&generate_arg(i), typ))
        .collect();
    Type::Function(arguments, Box::new(ret), h.clone())
}

/// The parameters' types, `None` left open, and the context they are valid in.
fn infer_parameters(
    context: &Context,
    parameters: &[Lang],
    given: &[Option<Type>],
    body: &Lang,
) -> (Vec<Type>, Context) {
    let names: Vec<Option<String>> = parameters
        .iter()
        .map(|p| Var::from_language(p.clone()).map(|var| var.get_name()))
        .collect();
    let mut solver = Solver {
        parent: Vec::new(),
        classes: Vec::new(),
        comparisons: Vec::new(),
        types: Vec::new(),
        rigids: HashMap::new(),
    };
    let mut current: Vec<Type> = given
        .iter()
        .enumerate()
        .map(|(i, typ)| typ.clone().unwrap_or_else(|| open_type(i)))
        .collect();
    let mut solved_context = context.clone();
    for _ in 0..MAX_PASSES {
        solver.parent.clear();
        solver.classes.clear();
        let mut scope = Scope {
            context: body_context(&solved_context, parameters, &current),
            params: HashMap::new(),
        };
        let mut ids = Vec::with_capacity(given.len());
        for (name, typ) in names.iter().zip(given) {
            let id = typ.is_none().then(|| solver.new_param());
            if let (Some(name), Some(id)) = (name, id) {
                scope.params.insert(name.clone(), id);
            }
            ids.push(id);
        }
        solver.visit(&mut body.clone(), &scope, &mut Bound::new());
        solver.settle_comparisons();
        let (types, extended) = solver.solution(context);
        let stable = types == solver.types;
        current = given
            .iter()
            .zip(&ids)
            .enumerate()
            .map(|(i, (typ, id))| match (typ, id) {
                (Some(typ), _) => typ.clone(),
                (None, Some(id)) if !is_open(&types[*id]) => types[*id].clone(),
                _ => open_type(i),
            })
            .collect();
        // Nothing learned: a second pass would see the same types.
        let nothing_learned = types.iter().all(is_open);
        solver.types = types;
        solved_context = extended;
        if stable || nothing_learned {
            break;
        }
    }
    (current, solved_context)
}

/// Types a closure. `expected` holds the parameter types of the function type
/// it is checked against, when there is one: they are used before inference.
pub fn typing_closure(context: &Context, expr: &Lang, expected: Option<&Type>) -> TypeContext {
    let (parameters, body, h) = parts(expr);
    let expected: Vec<Option<Type>> = match expected.map(|t| reduce_type(context, t)) {
        Some(Type::Function(arguments, _, _)) if arguments.len() == parameters.len() => arguments
            .iter()
            .map(|a| Some(a.get_type()).filter(|t| is_known(t) && !signature_normalization::has_bounded(t)))
            .collect(),
        _ => vec![None; parameters.len()],
    };
    let given: Vec<Option<Type>> = parameters
        .iter()
        .zip(expected)
        .map(|(p, expected)| annotation(p).or(expected))
        .collect();

    let (mut types, mut inner) = infer_parameters(context, parameters, &given, body);
    let mut typed = typing(&body_context(&inner, parameters, &types), body);
    let is_bounded = |(typ, given): (&Type, &Option<Type>)| {
        given.is_none()
            && matches!(typ, Type::Generic(name, _) if is_rigid_name(name) && context.get_interface_constraint(name).is_none())
    };
    if typed.has_errors() && types.iter().zip(&given).any(is_bounded) {
        // The body asks more of a parameter than operators: leave it unchecked.
        types = types
            .iter()
            .zip(&given)
            .enumerate()
            .map(|(i, pair)| if is_bounded(pair) { open_type(i) } else { pair.0.clone() })
            .collect();
        inner = context.clone();
        typed = typing(&body_context(&inner, parameters, &types), body);
    }

    let ret = typed.value;
    let function = name_bounds(&closure_type(&types, ret, h), context, &inner);
    // While a parameter is unknown, errors may only come from that. Once every
    // one has a type, they are final.
    let settled = !types.is_empty() && !types.iter().any(is_open);
    let errors = if settled { typed.errors } else { Vec::new() };
    TypeContext::new(function, expr.clone(), context.clone()).with_errors(errors)
}

/// Turns the rigid variables `inner` adds to `outer` into `Add@A`, `Mul@B`, …
/// skipping the ids the type already uses (those of a nested closure).
fn name_bounds(function: &Type, outer: &Context, inner: &Context) -> Type {
    let mut used: BTreeSet<String> = BTreeSet::new();
    signature_normalization::visit(function, &mut |t| {
        if let Type::Bounded(id, _, _) = t {
            used.insert(id.clone());
        }
    });
    let mut free = ('A'..='Z').map(|c| c.to_string()).filter(|id| !used.contains(id));
    let mut names: HashMap<String, Type> = HashMap::new();
    signature_normalization::rewrite(function, &mut |t| {
        let Type::Generic(name, h) = t else { return None };
        if !is_rigid_name(name) || outer.get_interface_constraint(name).is_some() {
            return None;
        }
        let methods = inner.get_interface_constraint(name)?;
        if let Some(named) = names.get(name) {
            return Some(named.clone());
        }
        let bound = combined_bound(outer, &operators_of(methods))?;
        let named = Type::Bounded(free.next()?, Box::new(bound), h.clone());
        names.insert(name.clone(), named.clone());
        Some(named)
    })
}

/// The operators an inferred bound was built from.
fn operators_of(bound: &Type) -> BTreeSet<usize> {
    let Type::Interface(methods, _) = bound else {
        return BTreeSet::new();
    };
    OPERATOR_INTERFACES
        .iter()
        .enumerate()
        .filter(|(_, (_, symbol))| methods.iter().any(|m| m.get_argument_str() == format!("`{symbol}`")))
        .map(|(i, _)| i)
        .collect()
}

/// Types a closure passed to a function before the callee says what it expects:
/// every unannotated parameter is a type variable, and the body is typed again
/// once the call is resolved (`specialize_lambda`).
pub fn typing_closure_argument(context: &Context, expr: &Lang) -> TypeContext {
    let (parameters, body, h) = parts(expr);
    let types: Vec<Type> = parameters
        .iter()
        .enumerate()
        .map(|(i, p)| annotation(p).unwrap_or_else(|| open_type(i)))
        .collect();
    let settled = !types.is_empty() && !types.iter().any(is_open);
    let typed = typing(&body_context(context, parameters, &types), body);
    let errors = if settled { typed.errors } else { Vec::new() };
    TypeContext::new(closure_type(&types, typed.value, h), expr.clone(), context.clone()).with_errors(errors)
}

/// A closure bound to a name with parameters nothing gives a type to: what is
/// needed to type its body again where their types are known.
#[derive(Debug, Clone, PartialEq)]
pub struct OpenClosure {
    pub lambda: Lang,
    /// The context of the definition: implementations are looked up there.
    pub context: Context,
}

impl OpenClosure {
    /// The closure typed with `types` as its parameter types.
    pub fn typed_with(&self, types: &[Type]) -> TypeContext {
        let expected = closure_type(types, builder::any_type(), &HelpData::default());
        typing_closure(&self.context, &self.lambda, Some(&expected))
    }

    /// `a = bool`, for a message about a call.
    pub fn assignment(&self, types: &[Type]) -> String {
        parts(&self.lambda)
            .0
            .iter()
            .filter_map(|p| Var::from_language(p.clone()))
            .zip(types)
            .map(|(var, typ)| format!("{} = {}", var.get_name(), typ.pretty()))
            .collect::<Vec<_>>()
            .join(", ")
    }

    /// `(Cat) -> char`, one line per implementation the body can use: only for
    /// one parameter passed to one call with at most four of them.
    pub fn signatures(&self) -> Option<Vec<String>> {
        let (parameters, body, _) = parts(&self.lambda);
        let [parameter] = parameters else {
            return None;
        };
        let name = Var::from_language(parameter.clone())?.get_name();
        let mut calls = Vec::new();
        calls_taking(body, &name, &mut calls);
        let [(callee, position, arity)] = &calls[..] else {
            return None;
        };
        let candidates = candidates(&self.context, callee, *arity);
        if !(2..=4).contains(&candidates.len()) {
            return None;
        }
        let lines: Vec<String> = candidates
            .iter()
            .filter_map(|signature| {
                let typ = signature.get_param_types().get(*position)?.clone();
                let typed = self.typed_with(std::slice::from_ref(&typ));
                let Type::Function(_, ret, _) = &typed.value else {
                    return None;
                };
                (!typed.has_errors()).then(|| format!("({}) -> {}", typ.pretty(), ret.pretty()))
            })
            .collect();
        (!lines.is_empty()).then_some(lines)
    }
}

/// The signatures of `name` that take `arity` arguments, each one once.
fn candidates(context: &Context, name: &str, arity: usize) -> Vec<FunctionType> {
    let mut seen = BTreeSet::new();
    Var::from_name(name)
        .get_functions_from_name(context)
        .into_iter()
        .filter(|f| f.is_variadic() || f.get_param_types().len() == arity)
        .filter(|f| seen.insert(f.get_param_types().iter().map(Type::pretty).collect::<Vec<_>>()))
        .collect()
}

/// The calls taking `name` itself as an argument: callee, position, arity.
fn calls_taking(lang: &Lang, name: &str, calls: &mut Vec<(String, usize, usize)>) {
    if let Lang::FunctionApp {
        identifier, arguments, ..
    } = lang
    {
        if let Lang::Variable { name: callee, .. } = identifier.as_ref() {
            for (i, argument) in arguments.iter().enumerate() {
                if matches!(argument, Lang::Variable { name: n, .. } if n == name) {
                    calls.push((callee.clone(), i, arguments.len()));
                }
            }
        }
    }
    visit_children(&mut lang.clone(), &mut Bound::new(), &mut |child, _| {
        calls_taking(child, name, calls)
    });
}

/// Whether `lang` passes `name` to a function or reads one of its fields.
fn calls_or_reads(lang: &Lang, name: &Bound) -> bool {
    let here = match lang {
        Lang::FunctionApp { arguments, .. } => arguments.iter().any(|a| mentions(a, name)),
        Lang::Operator {
            operator: Op::Dollar(_) | Op::Dot(_),
            rhs,
            lhs,
            ..
        } => mentions(rhs, name) || mentions(lhs, name),
        // The type of `a[1]` is only known once the type of `a` is.
        Lang::ArrayIndexing { identifier, .. } => mentions(identifier, name),
        _ => false,
    };
    let mut found = here;
    visit_children(&mut lang.clone(), &mut Bound::new(), &mut |child, _| {
        found |= calls_or_reads(child, name)
    });
    found
}

/// The parameters of `lambda`, typed `typ`, that keep it open: no type, and a
/// body that calls a function or reads a field with them.
pub fn open_parameters(lambda: &Lang, typ: &Type) -> Vec<String> {
    let (Lang::Lambda { parameters, body, .. }, Type::Function(arguments, _, _)) = (lambda, typ) else {
        return Vec::new();
    };
    parameters
        .iter()
        .zip(arguments)
        .filter(|(p, a)| annotation(p).is_none() && is_open(&a.get_type()))
        .filter_map(|(p, _)| Var::from_language(p.clone()).map(|var| var.get_name()))
        .filter(|name| calls_or_reads(body, &Bound::from([name.clone()])))
        .collect()
}

/// Whether the body of `lambda` calls a function or reads a field with one of
/// its parameters: its errors at a given type are then final.
pub fn depends_on_parameters(lambda: &Lang) -> bool {
    let Lang::Lambda { parameters, body, .. } = lambda else {
        return false;
    };
    let names: Bound = parameters
        .iter()
        .filter(|p| annotation(p).is_none())
        .filter_map(|p| Var::from_language(p.clone()).map(|var| var.get_name()))
        .collect();
    !names.is_empty() && calls_or_reads(body, &names)
}

/// Whether `typ` is a function with `I@Id` parameters.
pub fn is_bounded_function(typ: &Type) -> bool {
    matches!(typ, Type::Function(arguments, _, _)
        if arguments.iter().any(|a| signature_normalization::has_bounded(&a.get_type())))
}

/// `(Add@A, Add@A) -> Add@A` used where `(int, int) -> int` is expected: the
/// function with its ids bound to the expected parameter types. `None` when it
/// has no id, or when those types do not satisfy the bounds.
pub fn instantiate_function(context: &Context, function: &Type, expected: &Type) -> Option<Type> {
    let (Type::Function(have, ret, h), Type::Function(want, _, _)) = (function, reduce_type(context, expected)) else {
        return None;
    };
    if !is_bounded_function(function) {
        return None;
    }
    let params: Vec<Type> = have.iter().map(|a| a.get_type()).collect();
    let wanted: Vec<Type> = want.iter().map(|a| a.get_type()).collect();
    match signature_normalization::instantiate_at_call(context, &params, ret, false, &wanted) {
        CallInstance::Instantiated(params, ret) => Some(closure_type(&params, ret, h)),
        _ => None,
    }
}

/// `(Add@A, Add@A) -> Add@A` with its ids as plain type variables, for matching
/// against a signature whose own generics are not known yet.
pub fn without_bounds(function: &Type) -> Type {
    signature_normalization::rewrite(function, &mut |t| match t {
        Type::Bounded(id, _, h) => Some(Type::Generic(format!("T{id}"), h.clone())),
        _ => None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::processes::parsing::parse_from_string;
    use crate::processes::type_checking::typing_with_errors;
    use crate::processes::type_checking::TypingResult;

    fn check(source: &str) -> TypingResult {
        typing_with_errors(&Context::default(), &parse_from_string(source, "t.ty"))
    }

    /// The type of the last expression, as error messages print it.
    fn type_of(source: &str) -> String {
        let result = check(source);
        assert!(!result.has_errors(), "{source}: {:?}", result.display_errors());
        result.get_type().pretty()
    }

    fn codes(source: &str) -> Vec<&'static str> {
        check(source).get_errors().iter().map(|e| e.code()).collect()
    }

    #[test]
    fn operands_share_a_type_bounded_by_the_operator() {
        assert_eq!(type_of("{ a + b };"), "fn(a: Add@A, b: Add@A) -> Add@A");
        assert_eq!(type_of("{ a %% b };"), "fn(a: Rem@A, b: Rem@A) -> Rem@A");
        assert_eq!(
            type_of("\\(left, right) left - right;"),
            "fn(a: Sub@A, b: Sub@A) -> Sub@A"
        );
    }

    #[test]
    fn several_operators_combine_their_interfaces() {
        assert_eq!(
            type_of("{ a * a + b };"),
            "fn(a: Add & Mul@A, b: Add & Mul@A) -> Add & Mul@A"
        );
        // The order of the bound does not depend on the body.
        assert_eq!(
            type_of("{ a / b - a };"),
            "fn(a: Sub & Div@A, b: Sub & Div@A) -> Sub & Div@A"
        );
    }

    #[test]
    fn unrelated_parameters_get_their_own_id() {
        assert_eq!(
            type_of("{ list(sum = a + b, product = c * d) };"),
            "fn(a: Add@A, b: Add@A, c: Mul@B, d: Mul@B) -> list{product: Mul@B, sum: Add@A}"
        );
    }

    #[test]
    fn a_known_operand_replaces_the_variable() {
        assert_eq!(type_of("{ a * 2 };"), "fn(a: int) -> int");
        assert_eq!(type_of("{ a * a + b * 1.5 };"), "fn(a: num, b: num) -> num");
        assert_eq!(type_of("let step <- 2.5; { a + step };"), "fn(a: num) -> num");
        assert_eq!(type_of("{ a && b };"), "fn(a: bool, b: bool) -> bool");
    }

    #[test]
    fn comparisons_add_no_bound() {
        assert_eq!(type_of("{ a < 10 };"), "fn(a: T0) -> bool");
        assert_eq!(type_of("{ a + b > c };"), "fn(a: Add@A, b: Add@A, c: Add@A) -> bool");
        assert_eq!(type_of("{ a * a > 10 };"), "fn(a: int) -> bool");
    }

    #[test]
    fn parameters_without_operator_stay_open() {
        assert_eq!(type_of("{ a };"), "fn(a: T0) -> T0");
        assert_eq!(type_of("let any: Any <- 1; { a + any };"), "fn(a: T0) -> any");
    }

    #[test]
    fn nested_closures_share_the_captured_type() {
        assert_eq!(
            type_of("\\(left) \\(right) left + right;"),
            "fn(a: Add@A) -> fn(a: Add@A) -> Add@A"
        );
    }

    #[test]
    fn calls_are_checked_against_the_bound() {
        let add = "let plus <- { a + b };";
        assert_eq!(type_of(&format!("{add} plus(1, 2);")), "int");
        assert_eq!(type_of(&format!("{add} plus(1.5, 2.5);")), "num");
        assert_eq!(type_of(&format!("{add} plus([1, 2], [3, 4]);")), "[2, int]");
        assert_eq!(codes(&format!("{add} plus(1, \"x\");")), vec!["T042"]);
        let money = "type Money <- list { cents: int };
            let `+` <- fn(left: Money, right: Money): Money { left };
            let coin <- Money:{ cents = 1 };";
        assert_eq!(type_of(&format!("{add} {money} plus(coin, coin);")), "Money");
        // `Money` adds, but does not multiply.
        assert_eq!(
            codes(&format!("let both <- {{ a * a + b }}; {money} both(coin, coin);")),
            vec!["T042"]
        );
    }

    #[test]
    fn combined_bounds_can_be_written() {
        for bound in ["Add & Mul@A", "Add@A & Mul@A", "Mul & Add@A", "Add & Mul"] {
            let both = format!("let both <- fn(left: {bound}, right: {bound}): {bound} {{ left * left + right }};");
            assert_eq!(type_of(&format!("{both} both(2, 3);")), "int", "{bound}");
            assert_eq!(codes(&format!("{both} both(\"x\", \"y\");")), vec!["T042"], "{bound}");
        }
    }

    #[test]
    fn an_expected_function_type_comes_first() {
        assert_eq!(type_of("let half: (num) -> num <- { a / a }; half(2.0);"), "num");
        assert!(codes("let make <- fn(step: int): (int) -> int { { a + step } };").is_empty());
        assert!(codes("let plus <- { a + b }; let on_num: (num, num) -> num <- plus;").is_empty());
        assert!(!codes("let plus <- { a + b }; let bad: (char, char) -> char <- plus;").is_empty());
        assert!(!codes("let make <- fn(step: num): (int) -> int { { a + step } };").is_empty());
    }

    #[test]
    fn functions_as_arguments_are_checked() {
        let apply = "let apply <- fn(fun: (int, int) -> int, val: int): int { fun(val, val) };";
        assert_eq!(type_of(&format!("{apply} apply({{ a * b }}, 3);")), "int");
        assert_eq!(
            type_of(&format!("{apply} let plus <- {{ a + b }}; apply(plus, 3);")),
            "int"
        );
        assert_eq!(type_of("let plus <- { a + b }; reduce([1.5, 2.5], plus);"), "num");
        assert_eq!(
            codes("let plus <- { a * b }; reduce([\"x\", \"y\"], plus);"),
            vec!["T042"]
        );
        assert_eq!(codes("map([1.5, 2.5], { a * 2 });"), vec!["T042"]);
    }

    /// The callee says what the closure receives, so an overloaded function in
    /// its body resolves to one implementation.
    #[test]
    fn a_closure_argument_takes_the_types_the_callee_expects() {
        let types = "type Cat <- list { name: char }; type Dog <- list { age: int };\n\
            let ball <- fn(x: Cat): char { x$name }; let ball <- fn(x: Dog): int { x$age };\n\
            let dog <- Dog:{ age = 3 };\n";
        let on_dog = format!("{types} let on_dog <- fn(fun: (Dog) -> int): int {{ fun(dog) }};");
        assert_eq!(type_of(&format!("{on_dog} on_dog({{ ball(a) }});")), "int");
        assert_eq!(type_of(&format!("{on_dog} on_dog({{ a$age }});")), "int");
        assert_eq!(type_of(&format!("{on_dog} on_dog(\\(pet) ball(pet) + 1);")), "int");

        let on_cat = format!("{types} let on_cat <- fn(fun: (Cat) -> int): int {{ 1 }};");
        assert_eq!(codes(&format!("{on_cat} on_cat({{ ball(a) }});")), vec!["T042"]);
        let on_bool = format!("{types} let on_bool <- fn(fun: (bool) -> int): int {{ 1 }};");
        assert_eq!(codes(&format!("{on_bool} on_bool({{ ball(a) }});")), vec!["T042"]);

        let generic = format!("{types} let run <- fn(fun: (Dog) -> U): U {{ fun(dog) }};");
        assert_eq!(type_of(&format!("{generic} run({{ ball(a) }});")), "int");

        // The closure's result decides between two signatures of the callee.
        let both = format!(
            "{types} let pick <- fn(fun: (Cat) -> int): char {{ \"cat\" }}; let pick <- fn(fun: (Dog) -> int): int {{ 1 }};"
        );
        assert_eq!(type_of(&format!("{both} pick({{ ball(a) }});")), "int");
    }

    const BALL: &str = "type Cat <- list { name: char }; type Dog <- list { age: int };\n\
        let ball <- fn(x: Cat): char { x$name }; let ball <- fn(x: Dog): int { x$age };\n\
        let cat <- Cat:{ name = \"Tom\" }; let dog <- Dog:{ age = 3 }; let play <- { ball(a) };\n";

    #[test]
    fn one_implementation_gives_its_types_to_the_closure() {
        let shout = "let shout <- fn(s: char): char { s }; let echo <- { shout(a) };";
        assert!(codes(&format!("{shout} let word: char <- echo(\"a\");")).is_empty());
        assert_eq!(codes(&format!("{shout} echo(3);")), vec!["T042"]);
    }

    #[test]
    fn an_open_closure_is_typed_at_each_call() {
        assert_eq!(type_of(&format!("{BALL} play(cat);")), "char");
        assert_eq!(type_of(&format!("{BALL} play(dog);")), "int");
        assert_eq!(type_of(&format!("{BALL} let other <- play; other(dog);")), "int");
        assert_eq!(codes(&format!("{BALL} play(true);")), vec!["T042", "T089"]);
        assert!(codes(&format!("{BALL} let any: Any <- 3; play(any);")).is_empty());
        assert!(codes("let age <- { a$age }; age(3);").contains(&"T089"));
        // A new binding of the name is no longer the closure.
        assert!(codes(&format!("{BALL} let play <- fn(x: bool): int {{ 1 }}; play(true);")).is_empty());
    }

    #[test]
    fn an_open_closure_is_checked_where_it_is_passed() {
        let on_dog = format!("{BALL} let on_dog <- fn(fun: (Dog) -> int): int {{ fun(dog) }};");
        assert_eq!(type_of(&format!("{on_dog} on_dog(play);")), "int");
        let on_cat = format!("{BALL} let on_cat <- fn(fun: (Cat) -> int): int {{ fun(cat) }};");
        assert_eq!(codes(&format!("{on_cat} on_cat(play);")), vec!["T089", "T042"]);
        assert!(codes(&format!("{BALL} map([true, false], play);")).contains(&"T089"));
        assert!(codes(&format!("{BALL} map([true, false], {{ ball(a) }});")).contains(&"T042"));
    }

    #[test]
    fn an_open_closure_cannot_be_exported() {
        assert_eq!(codes("module tools { @pub let years <- { a$age }; };"), vec!["T090"]);
        assert!(codes("module tools { @pub let plus <- { a + b }; };").is_empty());
    }

    #[test]
    fn a_user_type_may_reuse_an_interface_name() {
        assert_eq!(
            type_of("module Own { @pub type Add <- list { left: int }; }; let plus <- { a + b }; plus(1, 2);"),
            "int"
        );
    }

    /// An operator belongs to one standard interface.
    #[test]
    fn each_operator_has_one_standard_interface() {
        let context = Context::default();
        for (name, symbol) in OPERATOR_INTERFACES {
            let method = format!("`{symbol}`");
            let mut owners: Vec<String> = context
                .aliases()
                .filter(|(_, typ)| matches!(typ, Type::Interface(methods, _) if methods.iter().any(|m| m.get_argument_str() == method)))
                .map(|(var, _)| var.get_name())
                .collect();
            owners.sort();
            assert_eq!(owners, vec![name.to_string()], "{symbol}");
        }
    }
}
