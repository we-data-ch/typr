use crate::components::context::config::Target;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::help_message::DoubleBuilder;
use crate::components::error_message::help_message::ErrorMsg;
use crate::components::error_message::help_message::SingleBuilder;
use crate::components::error_message::locatable::Locatable;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::r#type::type_system::TypeSystem;
use crate::components::r#type::Type;
use miette::Result;

/// What a non-exhaustive `match` leaves uncovered.
#[derive(Debug, Clone)]
pub enum MissingBranches {
    /// Tag names of a union, for a match without literal patterns.
    Variants(Vec<String>),
    /// For a match with literal patterns: the values and tags left out, and the members too
    /// wide to be listed (`int`, `num`, `char`, `Any`).
    Values { missing: Vec<String>, open: Vec<String> },
}

impl MissingBranches {
    fn message(&self) -> String {
        match self {
            MissingBranches::Variants(names) => format!(
                "Non-exhaustive match: missing variant{} {}",
                if names.len() > 1 { "s" } else { "" },
                names.join(", ")
            ),
            MissingBranches::Values { missing, open } if open.is_empty() => {
                format!("Non-exhaustive match: missing {}", missing.join(", "))
            }
            MissingBranches::Values { open, .. } => {
                let open: Vec<String> = open.iter().map(|t| format!("`{t}`")).collect();
                format!(
                    "Non-exhaustive match: a match on {} needs a catch-all branch",
                    open.join(", ")
                )
            }
        }
    }
}

/// A diagnostic whose wording is written where the error is found.
#[derive(Debug, Clone, PartialEq)]
pub struct Explained {
    pub text: String,
    /// Shown under the source position.
    pub label: String,
    /// How to fix it.
    pub help: String,
    pub help_data: HelpData,
}

impl Explained {
    pub fn new(
        text: impl Into<String>,
        label: impl Into<String>,
        help: impl Into<String>,
        help_data: &HelpData,
    ) -> Box<Self> {
        Box::new(Explained {
            text: text.into(),
            label: label.into(),
            help: help.into(),
            help_data: help_data.clone(),
        })
    }
}

#[derive(Debug, Clone)]
pub enum TypeError {
    Let(Type, Type),
    Param(Type, Type),
    UndefinedFunction(Var),
    UndefinedVariable(Lang),
    UnmatchingReturnType(Type, Type),
    ImmutableVariable(Var, Var),
    PrivateVariable(Var, Var),
    GenericPatternMatch(Type, Type),
    FieldNotFound((String, HelpData), Type),
    WrongExpression(HelpData),
    WrongIndexing(Type, Type),
    AliasNotFound(Type),
    /// A type alias name resolves to a real alias declared in another module,
    /// but that module's member was never brought into this scope via `use`
    /// — distinguished from `AliasNotFound` (a genuinely unknown name) so the
    /// message can point at the fix — `(alias_name, module_name, position)`.
    AliasNotImported(String, String, HelpData),
    /// A variable or function name resolves to a real member declared in
    /// another module, but that module's member was never brought into this
    /// scope via `use` — the ordinary-name counterpart of `AliasNotImported`.
    /// `(name, module_name, is_public, position)`: `is_public` distinguishes
    /// a straightforward `use M::name;` fix from a member that also needs
    /// `@pub`/`@export` before that `use` will actually work.
    VariableNotImported(String, String, bool, HelpData),
    FunctionNotFound(Var),
    /// An operator used with no definition in scope: `(operator, operand type, position)`. The
    /// type is given for a comparison, which only some operands need a definition for.
    OperatorNotDefined(String, Option<String>, HelpData),
    /// A custom operator that does not take exactly two parameters without a default:
    /// `(operator, parameter count, position)`.
    OperatorArity(String, usize, HelpData),
    AliasMissingGenerics(String, Vec<String>, Type),
    InterfaceReturnOnly(Type),
    UnknownTypeConstructor(String, HelpData),
    /// A field is provided more than once in a `TypeName:{ ... }` constructor call.
    DuplicateField(String, HelpData),
    /// A field required by the record type isn't covered by explicit fields nor a spread.
    MissingField(String, Type, HelpData),
    /// A `..source` spread variable isn't of the exact same alias as the constructed type.
    SpreadTypeMismatch(Type, Type, HelpData),
    /// A type-level operator (`+ - * /` or `&`) was applied to operand(s) outside
    /// its domain of definition (e.g. `+` on a `char`, `&` on an `int`).
    InvalidTypeOperatorDomain(String, HelpData),
    /// A field annotated `@Type` (named type embedding, E-EMBED-002) doesn't have
    /// kind `Record` — `(field_name, embedded_type, position)`.
    EmbedNonRecord(String, Type, HelpData),
    /// Two or more embedded fields provide a function with the same name
    /// (E-EMBED-001) — `(function_name, field_names, position)`.
    EmbedCollision(String, Vec<String>, HelpData),
    /// An explicit function definition collides with a function already inherited
    /// through named type embedding (E-EMBED-003) —
    /// `(function_name, type_name, source_field_name, position)`.
    EmbedConflict(String, String, String, HelpData),
    /// A generic's kind sigil conflicts with another occurrence of the same
    /// generic name within the same function signature (sigils.md §7) —
    /// `(established_kind_desc, conflicting_kind_desc, position)`.
    KindMismatch(String, String, HelpData),
    /// `Self:{ ... }` (generic_constructor.md §8.1) used with no enclosing
    /// function parameter to anchor it, or without the required `...base`
    /// spread.
    SelfOutsideContext(HelpData),
    /// A parameter with no default value follows a parameter that has one
    /// (e.g. `fn(a: int = 1, b: int): int { ... }`) — `(param_name, position)`.
    NonTrailingDefaultParam(String, HelpData),
    /// A `use module::Name` imports a member that exists but is private (no `@pub`/`@export`) —
    /// `(member_name, module_name, position)`.
    PrivateImport(String, String, HelpData),
    /// A circular dependency was detected during type-checking: module `name` is
    /// already being type-checked when a `use` directive targeting it was
    /// encountered.
    CircularModuleDependency {
        module_name: String,
        help_data: HelpData,
    },
    /// A concrete type doesn't structurally implement an interface: one or
    /// more required methods have no counterpart at all —
    /// `(concrete_type, interface_type, missing_method_names, position)`.
    /// See `interface_satisfaction.rs` / `interface_constructeurs.md`.
    InterfaceNotSatisfied(Type, Type, Vec<String>, HelpData),
    /// A concrete type has a method matching a required interface method by
    /// name, but its signature isn't compatible (contravariant params /
    /// covariant return, RFC §8.1) — `(method_name, required_signature,
    /// found_signature, position)`.
    IncompatibleInterfaceMethod(String, Type, Type, HelpData),
    /// A `match` over a tag-union scrutinee doesn't cover every variant, and
    /// has no catch-all (`_ => ...` / `name => ...`) branch either —
    /// `(missing_tag_names, position)`.
    NonExhaustiveMatch(MissingBranches, HelpData),
    /// A `match` pattern's shape can never match its scrutinee's type at all
    /// (e.g. a tag pattern `.Foo(..)` naming a variant the scrutinee's union
    /// doesn't have, or a tag/tuple/record pattern against a scrutinee that
    /// isn't tag/tuple/record-shaped) — `(pattern_description, scrutinee_type,
    /// position)`.
    PatternTypeMismatch(String, Type, HelpData),
    /// A literal appears in two branches of one `match` — `(literal, position)`.
    DuplicateMatchBranch(String, HelpData),
    /// A literal pattern against a vector scrutinee — `(scrutinee_type, position)`.
    NonScalarLiteralPattern(Type, HelpData),
    /// A `match` pattern shape isn't supported by the checker (e.g. a nested
    /// pattern inside a tag/tuple/record pattern) — `(pattern_description,
    /// position)`. Raised instead of silently dropping the bindings the
    /// nested pattern would have introduced.
    UnsupportedPattern(String, HelpData),
    /// A generic alias is referenced with the wrong number of concrete type
    /// arguments (e.g. `Option` bare or `Option<int, char>` where `Option<T>`
    /// takes exactly one) — `(alias_name, expected_arity, found_arity,
    /// position)`. Without this check `reduce_alias`'s `generics.zip(concret_types)`
    /// silently truncates: extra args are dropped, missing ones leave
    /// unsubstituted `Generic` placeholders in the reduced type.
    AliasArityMismatch(String, usize, usize, HelpData),
    /// `break`/`next` used outside of any enclosing loop body — `(keyword,
    /// position)`. R would fail at runtime with a similarly-shaped error, but
    /// silently: catching it at compile time (audit_type_checking.md C2).
    LoopControlOutsideLoop(String, HelpData),
    /// A `DataFrame` literal column isn't vector-shaped — `(column_name,
    /// column_type, position)`. Without this check the DataFrame's index
    /// silently fell back to `Any` (audit_type_checking.md D1).
    DataFrameColumnNotVector(String, Type, HelpData),
    /// Two `DataFrame` literal columns have statically known, differing
    /// lengths — `(first_column_name, first_len, second_column_name,
    /// second_len, position)` (audit_type_checking.md D1).
    DataFrameColumnLengthMismatch(String, i32, String, i32, HelpData),
    /// `Union.Variant:{ field = val }` / `TagName:{ field = val }` (and the
    /// bare, brace-less form) used against a real `Type::Tag` union member.
    /// Tag constructors always take exactly one positional payload
    /// (`.Variant(value)`, or `.Variant(:{...})` when the payload itself is
    /// record-shaped) — never named record-style fields, and never zero
    /// arguments when the payload isn't empty. The generated R constructor
    /// is always `Variant <- function(x) { ... }`, so this construct
    /// type-checked but crashed at runtime with "unused argument"
    /// (audit_type_checking.md U1) before this check existed —
    /// `(variant_name, union_name, position)`.
    TagFieldConstructorNotSupported(String, String, HelpData),
    /// `Union.Variant`/`Union.Variant:{...}` names a variant that isn't a
    /// member of `Union`'s declared union type at all — `(variant_name,
    /// union_name, position)`.
    UnknownUnionVariant(String, String, HelpData),
    /// The called name *is* bound to one or more function signatures, but none
    /// of them accepts the argument types of this call (wrong arity, or no
    /// overload matching the argument types). Distinguished from
    /// `FunctionNotFound` (a genuinely unknown name) so a call like `f()` on a
    /// 1-parameter function reads as an argument mismatch instead of the
    /// misleading "not defined in this scope" —
    /// `(function_name, call_arg_types, available_signatures_pretty, position)`.
    NoMatchingSignature(String, Vec<Type>, Vec<String>, Option<String>, HelpData),
    /// `name<Type>` (turbofish-style forced S3 dispatch) names a type with no
    /// registered implementation of `name` — the compile-time counterpart of
    /// what would otherwise be a runtime "could not find function
    /// `name.Suffix`" error in the generated R —
    /// `(function_name, forced_type, available_types, position)`.
    NoDispatchImplementation(String, Type, Vec<Type>, HelpData),
    /// `\f(name = v)` where no signature of `f` has every named parameter —
    /// `(function_name, named_arguments, position)`.
    PartialUnknownParameter(String, Vec<String>, HelpData),
    /// `\f(a = b)` where `b` is also a parameter left open, so the value would
    /// read the closure's own argument — `(argument, hole, position)`.
    PartialCapture(String, String, HelpData),
    /// Two declarations of one function overlap (`overload_overlap.rs`).
    OverlappingOverloads(Box<Explained>),
    /// Two overloads accept the argument and neither is more specific.
    AmbiguousCall(Box<Explained>),
    /// A union argument is covered by separate overloads, not by a single one.
    UnionNeedsOneOverload(Box<Explained>),
    /// An `Any` argument given to a typed function without a turbofish.
    AnyNeedsTurbofish(Box<Explained>),
    /// `\f(k = v)` where several overloads of `f` fit.
    PartialNeedsTurbofish(Box<Explained>),
    /// `\f(k = [..])` where `k` is a scalar parameter.
    PartialLift(Box<Explained>),
    /// `p.name` used to read a field.
    DotFieldRead(Box<Explained>),
    /// A first parameter whose union members can't be told apart at run time.
    UndispatchableUnion(Box<Explained>),
    /// A call refused because an argument is not the interface the parameter
    /// asks for, with the method that says why.
    InterfaceMismatch(Box<Explained>),
    /// A parametrized interface that could never be checked: an unused
    /// parameter, or a method generic found only in a return type.
    InterfaceDeclaration(Box<Explained>),
    /// A call to an untyped R function (`Lang::RFunction`, RFC 0028) supplied
    /// the wrong number of arguments. Distinguished from `NoMatchingSignature`
    /// because the callee has exactly one signature and no argument types to
    /// report — only arity was ever checked, and saying so avoids exposing
    /// the internal `UnknownFunction` placeholder to someone who wrote plain
    /// R — `(function_name, expected_arity, got_arity, position)`.
    UntypedFunctionArity(String, usize, usize, HelpData),
    /// `T & p` where `T` cannot carry the property `p` (`int & length(3)`).
    /// `(message, position)` — the message comes from `apply_refinements`.
    InvalidRefinement(String, HelpData),
    /// A refined type no value can inhabit (`int & (> 5) & (< 3)`).
    UnsatisfiableRefinement(String, HelpData),
    /// `Lovable@A` and `Printable@A` in one signature: `(id, first_bound, other_bound, position)`.
    ConflictingBound(String, String, String, HelpData),
    /// `fn(a: T, b: Lovable@T)`: an `I@Id` id that is also a free generic. `(id, position)`.
    BoundCollidesWithGeneric(String, HelpData),
    /// A call binds one `I@Id` to two different types:
    /// `(id, first_type, first_arg_position, second_type, second_arg_position)`.
    IdBoundToTwoTypes(String, String, HelpData, String, HelpData),
    /// `e$field` where `e`'s type is neither a record, a module nor a data
    /// frame (e.g. a vector alias) — `(field_name, type_display, position)`.
    FieldAccessOnNonRecord(String, String, HelpData),
    /// `...e` (record literal or constructor spread) where `e` isn't a
    /// record — `(type_display, position)`.
    SpreadNonRecord(String, HelpData),
    /// A root (`main`, a `@pub` member, the top level) can't be built for `target`
    /// because something it uses isn't available there
    /// (rfcs/0032-compilation-targets.md §4).
    NotAvailableOnTarget(Box<TargetUnavailable>),
    /// `@target(...)` promises more targets than the definition's body and
    /// externals can serve.
    TargetDeclarationViolated(Box<TargetViolation>),
    /// An exported function's signature has a type that doesn't cross the R <-> Rust boundary
    /// (`--platform extendr`, rfcs/0032-compilation-targets.md §6).
    NotExportable(Box<BoundaryViolation>),
    /// A function whose return type is tied to a record parameter
    /// (`fn(x: list{a: int}): list{a: int}`) returned something that is not the
    /// caller's record: `(declared, found)` (rfcs/0035-record-bound-generics.md).
    RecordReturnNotCaller(Type, Type),
    /// A value that may carry other fields flows into an `exact` slot:
    /// `(expected, found)`.
    ExactMismatch(Type, Type),
    /// A lowercase name that is no built-in type, used where a type is
    /// expected (`type Fab <- fab;`, a field typed `strin`).
    UnknownTypeName(String, HelpData),
    /// A contract file defines something instead of declaring it: the name
    /// (rfcs/0037-project-ledger.md, "Contract files and conformance").
    ContractBody(String, HelpData),
    /// A contract file imports a module of `TypR/` (`mod x;`, `use x::y;`): `T067`.
    ContractImport(String, HelpData),
    /// A contract describes module `m` (`module m { … }`) and `TypR/` has none: `T065`.
    ContractModuleMissing(String, HelpData),
    /// A promised module member (`m::f`) is defined without `@pub`: `T068`.
    ContractPrivate(String, HelpData),
    /// A type declared in a contract file is declared again in `TypR/`.
    ContractRedeclared(String, HelpData),
    /// `@name: T;` in a contract, with no definition of `name` in `TypR/`.
    ContractMissing(String, Type, HelpData),
    /// `@name: T;` in a contract, defined in `TypR/` with another signature:
    /// `(name, promised, found)`.
    ContractMismatch(String, Type, Type, HelpData),
    /// `$value` / `.value` is used on a tag union that has a bare variant or
    /// mixes tags with non-tag members.
    TagWithoutValue {
        bare_names: Vec<String>,
        non_tag_names: Vec<Type>,
        union_type: Type,
        help_data: HelpData,
    },
    /// `$value` / `.value` is used as an assignment target.
    TagValueReadOnly(HelpData),
    /// An `embed State<T>::...` directive that cannot be applied — `(reason, position)`.
    InvalidStateLift(String, HelpData),
    /// Lifting `name` onto a `State` would shadow something — `(name, reason, position)`.
    StateLiftCollision(String, String, HelpData),
}

/// Payload of [`TypeError::NotExportable`].
#[derive(Debug, Clone)]
pub struct BoundaryViolation {
    pub name: String,
    /// `parameter `m`` or `the return type`.
    pub position: String,
    /// The offending type as the user would write it.
    pub ty: String,
    /// Why it doesn't cross, e.g. "`Model` is a union".
    pub reason: String,
    pub site: HelpData,
}

/// Payload of [`TypeError::NotAvailableOnTarget`].
#[derive(Debug, Clone)]
pub struct TargetUnavailable {
    pub root: String,
    pub target: Target,
    /// Where the root uses the offending definition (or the construct itself).
    pub use_site: HelpData,
    /// `root → … → leaf`, names only. Empty when the root contains the construct itself.
    pub chain: Vec<String>,
    /// The first definition on the chain, as written in the root. Equals `root` for a direct leak.
    pub offender: String,
    /// The targets `offender` is available on.
    pub offender_targets: Vec<Target>,
    /// Why the leaf lacks the target, e.g. "uses an `R { ... }` block".
    pub reason: String,
    pub reason_site: HelpData,
}

/// Payload of [`TypeError::TargetDeclarationViolated`].
#[derive(Debug, Clone)]
pub struct TargetViolation {
    pub name: String,
    pub declared: Vec<Target>,
    pub target: Target,
    pub declared_site: HelpData,
    pub reason: String,
    pub reason_site: HelpData,
}

impl TypeError {
    /// Get the primary HelpData containing position information for this error.
    pub fn get_help_data(&self) -> Option<HelpData> {
        match self {
            TypeError::Let(t1, _) => Some(t1.get_help_data()),
            TypeError::Param(t1, _) => Some(t1.get_help_data()),
            TypeError::UndefinedFunction(var) => Some(var.get_help_data()),
            TypeError::UndefinedVariable(lang) => Some(lang.get_help_data()),
            TypeError::UnmatchingReturnType(t1, _) => Some(t1.get_help_data()),
            TypeError::ImmutableVariable(var, _) => Some(var.get_help_data()),
            TypeError::PrivateVariable(var, _) => Some(var.get_help_data()),
            TypeError::GenericPatternMatch(t1, _) => Some(t1.get_help_data()),
            TypeError::FieldNotFound((_, h), _) => Some(h.clone()),
            TypeError::WrongExpression(h) => Some(h.clone()),
            TypeError::WrongIndexing(t1, _) => Some(t1.get_help_data()),
            TypeError::AliasNotFound(typ) => Some(typ.get_help_data()),
            TypeError::AliasNotImported(_, _, h) => Some(h.clone()),
            TypeError::VariableNotImported(_, _, _, h) => Some(h.clone()),
            TypeError::FunctionNotFound(var) => Some(var.get_help_data()),
            TypeError::OperatorNotDefined(_, _, h) => Some(h.clone()),
            TypeError::OperatorArity(_, _, h) => Some(h.clone()),
            TypeError::AliasMissingGenerics(_, _, typ) => Some(typ.get_help_data()),
            TypeError::InterfaceReturnOnly(typ) => Some(typ.get_help_data()),
            TypeError::UnknownTypeConstructor(_, h) => Some(h.clone()),
            TypeError::DuplicateField(_, h) => Some(h.clone()),
            TypeError::MissingField(_, _, h) => Some(h.clone()),
            TypeError::SpreadTypeMismatch(_, _, h) => Some(h.clone()),
            TypeError::InvalidTypeOperatorDomain(_, h) => Some(h.clone()),
            TypeError::EmbedNonRecord(_, _, h) => Some(h.clone()),
            TypeError::EmbedCollision(_, _, h) => Some(h.clone()),
            TypeError::EmbedConflict(_, _, _, h) => Some(h.clone()),
            TypeError::KindMismatch(_, _, h) => Some(h.clone()),
            TypeError::SelfOutsideContext(h) => Some(h.clone()),
            TypeError::UnknownTypeName(_, h) => Some(h.clone()),
            TypeError::ContractBody(_, h) => Some(h.clone()),
            TypeError::ContractImport(_, h) => Some(h.clone()),
            TypeError::ContractModuleMissing(_, h) => Some(h.clone()),
            TypeError::ContractPrivate(_, h) => Some(h.clone()),
            TypeError::ContractRedeclared(_, h) => Some(h.clone()),
            TypeError::ContractMissing(_, _, h) => Some(h.clone()),
            TypeError::ContractMismatch(_, _, _, h) => Some(h.clone()),
            TypeError::TagWithoutValue { help_data: h, .. } => Some(h.clone()),
            TypeError::TagValueReadOnly(h) => Some(h.clone()),
            TypeError::InvalidStateLift(_, h) => Some(h.clone()),
            TypeError::StateLiftCollision(_, _, h) => Some(h.clone()),
            TypeError::NonTrailingDefaultParam(_, h) => Some(h.clone()),
            TypeError::PrivateImport(_, _, h) => Some(h.clone()),
            TypeError::CircularModuleDependency { help_data: h, .. } => Some(h.clone()),
            TypeError::InterfaceNotSatisfied(_, _, _, h) => Some(h.clone()),
            TypeError::IncompatibleInterfaceMethod(_, _, _, h) => Some(h.clone()),
            TypeError::NonExhaustiveMatch(_, h) => Some(h.clone()),
            TypeError::PatternTypeMismatch(_, _, h) => Some(h.clone()),
            TypeError::DuplicateMatchBranch(_, h) => Some(h.clone()),
            TypeError::NonScalarLiteralPattern(_, h) => Some(h.clone()),
            TypeError::UnsupportedPattern(_, h) => Some(h.clone()),
            TypeError::AliasArityMismatch(_, _, _, h) => Some(h.clone()),
            TypeError::LoopControlOutsideLoop(_, h) => Some(h.clone()),
            TypeError::DataFrameColumnNotVector(_, _, h) => Some(h.clone()),
            TypeError::TagFieldConstructorNotSupported(_, _, h) => Some(h.clone()),
            TypeError::UnknownUnionVariant(_, _, h) => Some(h.clone()),
            TypeError::DataFrameColumnLengthMismatch(_, _, _, _, h) => Some(h.clone()),
            TypeError::NoMatchingSignature(_, _, _, _, h) => Some(h.clone()),
            TypeError::NoDispatchImplementation(_, _, _, h) => Some(h.clone()),
            TypeError::UntypedFunctionArity(_, _, _, h) => Some(h.clone()),
            TypeError::PartialUnknownParameter(_, _, h) => Some(h.clone()),
            TypeError::PartialCapture(_, _, h) => Some(h.clone()),
            TypeError::OverlappingOverloads(e)
            | TypeError::AmbiguousCall(e)
            | TypeError::UnionNeedsOneOverload(e)
            | TypeError::AnyNeedsTurbofish(e)
            | TypeError::PartialNeedsTurbofish(e)
            | TypeError::PartialLift(e)
            | TypeError::DotFieldRead(e)
            | TypeError::UndispatchableUnion(e)
            | TypeError::InterfaceMismatch(e)
            | TypeError::InterfaceDeclaration(e) => Some(e.help_data.clone()),
            TypeError::InvalidRefinement(_, h) => Some(h.clone()),
            TypeError::UnsatisfiableRefinement(_, h) => Some(h.clone()),
            TypeError::ConflictingBound(_, _, _, h) => Some(h.clone()),
            TypeError::BoundCollidesWithGeneric(_, h) => Some(h.clone()),
            TypeError::IdBoundToTwoTypes(_, _, _, _, h) => Some(h.clone()),
            TypeError::FieldAccessOnNonRecord(_, _, h) => Some(h.clone()),
            TypeError::SpreadNonRecord(_, h) => Some(h.clone()),
            TypeError::NotAvailableOnTarget(e) => Some(e.use_site.clone()),
            TypeError::TargetDeclarationViolated(e) => Some(e.declared_site.clone()),
            TypeError::NotExportable(e) => Some(e.site.clone()),
            TypeError::RecordReturnNotCaller(t1, _) => Some(t1.get_help_data()),
            TypeError::ExactMismatch(t1, _) => Some(t1.get_help_data()),
        }
    }

    /// Stable identifier for this error variant, independent of its message text.
    /// Assigned once in declaration order (T001..) — never renumber an existing
    /// code when adding/removing/reordering variants, only append the next free one.
    /// T058-T062 are the warnings of `processes::schema::gen_annotations`.
    pub fn code(&self) -> &'static str {
        match self {
            TypeError::Let(..) => "T001",
            TypeError::Param(..) => "T002",
            TypeError::UndefinedFunction(..) => "T003",
            TypeError::UndefinedVariable(..) => "T004",
            TypeError::UnmatchingReturnType(..) => "T005",
            TypeError::ImmutableVariable(..) => "T006",
            TypeError::PrivateVariable(..) => "T007",
            TypeError::GenericPatternMatch(..) => "T008",
            TypeError::FieldNotFound(..) => "T009",
            TypeError::WrongExpression(..) => "T010",
            TypeError::WrongIndexing(..) => "T011",
            TypeError::AliasNotFound(..) => "T012",
            TypeError::AliasNotImported(..) => "T013",
            TypeError::VariableNotImported(..) => "T014",
            TypeError::FunctionNotFound(..) => "T015",
            TypeError::OperatorNotDefined(..) => "T085",
            TypeError::OperatorArity(..) => "T086",
            TypeError::AliasMissingGenerics(..) => "T016",
            TypeError::InterfaceReturnOnly(..) => "T017",
            TypeError::UnknownTypeConstructor(..) => "T018",
            TypeError::DuplicateField(..) => "T019",
            TypeError::MissingField(..) => "T020",
            TypeError::SpreadTypeMismatch(..) => "T021",
            TypeError::InvalidTypeOperatorDomain(..) => "T022",
            TypeError::EmbedNonRecord(..) => "T023",
            TypeError::EmbedCollision(..) => "T024",
            TypeError::EmbedConflict(..) => "T025",
            TypeError::KindMismatch(..) => "T026",
            TypeError::SelfOutsideContext(..) => "T027",
            TypeError::NonTrailingDefaultParam(..) => "T028",
            TypeError::PrivateImport(..) => "T029",
            TypeError::CircularModuleDependency { .. } => "T030",
            TypeError::InterfaceNotSatisfied(..) => "T031",
            TypeError::IncompatibleInterfaceMethod(..) => "T032",
            TypeError::NonExhaustiveMatch(..) => "T033",
            TypeError::PatternTypeMismatch(..) => "T034",
            TypeError::DuplicateMatchBranch(..) => "T071",
            TypeError::NonScalarLiteralPattern(..) => "T072",
            TypeError::UnsupportedPattern(..) => "T035",
            TypeError::AliasArityMismatch(..) => "T036",
            TypeError::LoopControlOutsideLoop(..) => "T037",
            TypeError::DataFrameColumnNotVector(..) => "T038",
            TypeError::DataFrameColumnLengthMismatch(..) => "T039",
            TypeError::TagFieldConstructorNotSupported(..) => "T040",
            TypeError::UnknownUnionVariant(..) => "T041",
            TypeError::NoMatchingSignature(..) | TypeError::InterfaceMismatch(..) => "T042",
            TypeError::NoDispatchImplementation(..) => "T043",
            TypeError::UntypedFunctionArity(..) => "T044",
            TypeError::PartialUnknownParameter(..) => "T075",
            TypeError::PartialCapture(..) => "T076",
            TypeError::OverlappingOverloads(..) => "T077",
            TypeError::AmbiguousCall(..) => "T078",
            TypeError::UnionNeedsOneOverload(..) => "T079",
            TypeError::AnyNeedsTurbofish(..) => "T080",
            TypeError::PartialNeedsTurbofish(..) => "T081",
            TypeError::PartialLift(..) => "T082",
            TypeError::DotFieldRead(..) => "T083",
            TypeError::UndispatchableUnion(..) => "T084",
            TypeError::InterfaceDeclaration(..) => "T087",
            TypeError::InvalidRefinement(..) => "T045",
            TypeError::UnsatisfiableRefinement(..) => "T046",
            TypeError::ConflictingBound(..) => "T047",
            TypeError::BoundCollidesWithGeneric(..) => "T048",
            TypeError::IdBoundToTwoTypes(..) => "T049",
            TypeError::FieldAccessOnNonRecord(..) => "T050",
            TypeError::SpreadNonRecord(..) => "T051",
            TypeError::NotAvailableOnTarget(..) => "T052",
            TypeError::TargetDeclarationViolated(..) => "T053",
            TypeError::NotExportable(..) => "T054",
            TypeError::RecordReturnNotCaller(..) => "T055",
            TypeError::ExactMismatch(..) => "T056",
            TypeError::UnknownTypeName(..) => "T057",
            TypeError::ContractBody(..) => "T063",
            TypeError::ContractImport(..) => "T067",
            TypeError::ContractPrivate(..) => "T068",
            TypeError::ContractRedeclared(..) => "T064",
            TypeError::ContractMissing(..) | TypeError::ContractModuleMissing(..) => "T065",
            TypeError::ContractMismatch(..) => "T066",
            TypeError::TagWithoutValue { .. } => "T069",
            TypeError::TagValueReadOnly(..) => "T070",
            TypeError::InvalidStateLift(..) => "T073",
            TypeError::StateLiftCollision(..) => "T074",
        }
    }

    /// Get a simple error message without file access (for LSP use).
    pub fn simple_message(&self) -> String {
        match self {
            TypeError::Let(t1, t2) => {
                format!("Type mismatch: expected {}, got {}", t1.pretty(), t2.pretty())
            }
            TypeError::Param(t1, t2) => {
                format!("Parameter type mismatch: expected {}, got {}", t1.pretty(), t2.pretty())
            }
            TypeError::UndefinedFunction(var) => {
                format!("Undefined function: {}", var.get_name())
            }
            TypeError::UndefinedVariable(lang) => {
                if let Some(var) = Var::from_language(lang.clone()) {
                    format!("Undefined variable: {}", var.get_name())
                } else {
                    "Undefined variable".to_string()
                }
            }
            TypeError::UnmatchingReturnType(t1, t2) => {
                format!("Return type mismatch: expected {}, got {}", t1.pretty(), t2.pretty())
            }
            TypeError::ImmutableVariable(var, _) => {
                format!("Cannot assign to immutable variable: {}", var.get_name())
            }
            TypeError::PrivateVariable(var, _) => {
                format!("Cannot access private variable: {}", var.get_name())
            }
            TypeError::GenericPatternMatch(t1, t2) => {
                format!("Cannot pattern match {} => {}", t1.pretty(), t2.pretty())
            }
            TypeError::FieldNotFound((name, _), typ) => {
                format!("Field '{}' not found on type {}", name, typ.pretty())
            }
            TypeError::WrongExpression(_) => "This expression doesn't type-check".to_string(),
            TypeError::WrongIndexing(t1, t2) => {
                format!("Cannot index {} with {}", t1.pretty(), t2.pretty())
            }
            TypeError::AliasNotFound(typ) => {
                format!("Type alias not found: {}", typ.pretty())
            }
            TypeError::AliasNotImported(name, module, _) => {
                format!(
                    "Alias '{}' is defined in module '{}' but not imported. Add `use {}::{};` or `use {}::*;`.",
                    name, module, module, name, module
                )
            }
            TypeError::VariableNotImported(name, module, is_public, _) => {
                if *is_public {
                    format!(
                        "'{}' is defined in module '{}' but not imported here. Add `use {}::{};` or `use {}::*;`.",
                        name, module, module, name, module
                    )
                } else {
                    format!(
                        "'{}' is defined in module '{}' but is private and not imported here. Add `use {}::{};` (after marking it `@pub` or `@export` in '{}').",
                        name, module, module, name, module
                    )
                }
            }
            TypeError::OperatorNotDefined(name, operand, _) => operator_not_defined(name, operand.as_deref()),
            TypeError::OperatorArity(name, found, _) => {
                format!("Operator `{name}` must take exactly 2 parameters, found {found}.")
            }
            TypeError::FunctionNotFound(var) => {
                format!(
                    "Function '{}' not defined for type {}",
                    var.get_name(),
                    var.get_type().pretty()
                )
            }
            TypeError::AliasMissingGenerics(name, generics, _) => {
                let generics_str = generics.join(", ");
                format!(
                    "The alias {} isn't catching every generics. You should write `type {}<{}> <- ...;` instead. If you don't want them as a parameter, you can replace them with `Any`.",
                    name, name, generics_str
                )
            }
            TypeError::InterfaceReturnOnly(typ) => {
                format!(
                    "Interface type '{}' appears only in return position. Use an opaque type instead: `opaque MyType <- ...`.",
                    typ.pretty()
                )
            }
            TypeError::UnknownTypeConstructor(name, _) => {
                format!(
                    "'{}' is used as a record constructor `{}[N]{{...}}` but is not declared. Add `typeconstructor {}[N] record;`.",
                    name, name, name
                )
            }
            TypeError::DuplicateField(name, _) => {
                format!("Field '{}' is provided more than once", name)
            }
            TypeError::MissingField(name, typ, _) => {
                format!("Field '{}' of type {} is missing", name, typ.pretty())
            }
            TypeError::SpreadTypeMismatch(expected, found, _) => {
                format!(
                    "Spread source has type {}, expected {}",
                    found.pretty(),
                    expected.pretty()
                )
            }
            TypeError::InvalidTypeOperatorDomain(message, _) => message.clone(),
            TypeError::EmbedNonRecord(name, typ, _) => {
                format!("Cannot embed non-record type '{}' in field '{}'", typ.pretty(), name)
            }
            TypeError::EmbedCollision(name, fields, _) => {
                format!(
                    "Function '{}' is provided by multiple embeddings: {}",
                    name,
                    fields.join(", ")
                )
            }
            TypeError::EmbedConflict(name, type_name, field, _) => {
                format!(
                    "Function '{}' already defined in '{}' through embedded field '{}'",
                    name, type_name, field
                )
            }
            TypeError::KindMismatch(expected, actual, _) => {
                format!(
                    "Kind mismatch: generic established as kind `{}` elsewhere but used as kind `{}` here",
                    expected, actual
                )
            }
            TypeError::UnknownTypeName(name, _) => {
                format!("Type {} not defined in this scope", name)
            }
            TypeError::ContractBody(name, _) => {
                format!("A contract file declares, it does not define: `{}` has a body", name)
            }
            TypeError::ContractModuleMissing(module, _) => {
                format!(
                    "The contract describes module `{}`, and TypR/ has no such module",
                    module
                )
            }
            TypeError::ContractPrivate(name, _) => {
                format!("`{}` is promised by the contract, and it is not public", name)
            }
            TypeError::ContractImport(import, _) => {
                format!(
                    "A contract file does not import modules: `{}` would read a module of TypR/",
                    import
                )
            }
            TypeError::ContractRedeclared(name, _) => {
                format!("Type {} is declared by the contract: remove this declaration", name)
            }
            TypeError::ContractMissing(name, typ, _) => {
                format!(
                    "The contract promises `{}: {}`, but TypR/ does not define `{}`",
                    name,
                    typ.pretty(),
                    name
                )
            }
            TypeError::ContractMismatch(name, promised, found, _) => {
                format!(
                    "`{}` is defined as {}, but the contract promises {}",
                    name,
                    found.pretty(),
                    promised.pretty()
                )
            }
            TypeError::TagWithoutValue {
                bare_names,
                non_tag_names,
                union_type,
                ..
            } => {
                if bare_names.len() == 1
                    && non_tag_names.is_empty()
                    && union_type.pretty() == format!(".{}", bare_names[0].trim_start_matches('.'))
                {
                    format!("`.{}` carries no value", bare_names[0].trim_start_matches('.'))
                } else if !bare_names.is_empty() {
                    format!("not every variant of {} carries a value", union_type.pretty())
                } else {
                    format!("`$value` reads a tag, and {} is not only tags", union_type.pretty())
                }
            }
            TypeError::TagValueReadOnly(_) => "the value of a tag is read-only".to_string(),
            TypeError::InvalidStateLift(reason, _) => format!("Invalid State embedding: {}", reason),
            TypeError::StateLiftCollision(name, reason, _) => {
                format!("Cannot lift '{}' onto the State: {}", name, reason)
            }
            TypeError::SelfOutsideContext(_) => {
                "Self is not defined here: no enclosing function parameter to anchor it".to_string()
            }
            TypeError::NonTrailingDefaultParam(name, _) => {
                format!(
                    "Parameter '{}' has no default value, but appears after a parameter that does",
                    name
                )
            }
            TypeError::PrivateImport(member, module, _) => {
                format!(
                    "'{}' is private in '{}': add `@pub` or `@export` before its declaration",
                    member, module
                )
            }
            TypeError::CircularModuleDependency { module_name, .. } => {
                format!(
                    "Circular module dependency: module '{}' is currently being \
                     type-checked — use of it inside its own body is not allowed",
                    module_name
                )
            }
            TypeError::InterfaceNotSatisfied(concrete, interface, missing, _) => {
                format!(
                    "Type {} does not implement interface {}\nmissing function{}: {}",
                    concrete.pretty(),
                    interface.pretty(),
                    if missing.len() > 1 { "s" } else { "" },
                    missing.join(", ")
                )
            }
            TypeError::IncompatibleInterfaceMethod(name, expected, found, _) => {
                format!(
                    "Function {} has incompatible signature\nexpected: {}\nfound:    {}",
                    name,
                    expected.pretty(),
                    found.pretty()
                )
            }
            TypeError::NonExhaustiveMatch(missing, _) => missing.message(),
            TypeError::PatternTypeMismatch(pattern, typ, _) => {
                format!("Pattern {} can never match value of type {}", pattern, typ.pretty())
            }
            TypeError::DuplicateMatchBranch(literal, _) => format!("Branch {} is repeated", literal),
            TypeError::NonScalarLiteralPattern(typ, _) => {
                format!("A literal pattern needs a scalar, found {}", typ.pretty())
            }
            TypeError::UnsupportedPattern(pattern, _) => {
                format!("Unsupported match pattern: {}", pattern)
            }
            TypeError::AliasArityMismatch(name, expected, found, _) => {
                format!(
                    "{} expects {} type argument{}, found {}",
                    name,
                    expected,
                    if *expected > 1 { "s" } else { "" },
                    found
                )
            }
            TypeError::LoopControlOutsideLoop(keyword, _) => {
                format!("'{}' used outside of a loop", keyword)
            }
            TypeError::DataFrameColumnNotVector(name, typ, _) => {
                format!("DataFrame column '{}' must be a vector, found {}", name, typ.pretty())
            }
            TypeError::DataFrameColumnLengthMismatch(name1, len1, name2, len2, _) => {
                format!(
                    "DataFrame columns have mismatched lengths: '{}' has {}, '{}' has {}",
                    name1, len1, name2, len2
                )
            }
            TypeError::TagFieldConstructorNotSupported(variant_name, union_name, _) => {
                format!(
                    "'{}' is a tag of union '{}'; it can't be constructed with `:{{ field = val }}` syntax",
                    variant_name, union_name
                )
            }
            TypeError::UnknownUnionVariant(variant_name, union_name, _) => {
                format!("'{}' is not a variant of union '{}'", variant_name, union_name)
            }
            TypeError::NoMatchingSignature(name, arg_types, signatures, _, _) => {
                format!(
                    "No signature of '{}' matches this call with ({}); available: {}",
                    name,
                    arg_types.iter().map(|t| t.pretty()).collect::<Vec<_>>().join(", "),
                    signatures.join(" | ")
                )
            }
            TypeError::NoDispatchImplementation(name, forced_type, available, _) => {
                format!(
                    "No implementation of '{}' for type '{}'; available: {}",
                    name,
                    forced_type.pretty(),
                    available.iter().map(|t| t.pretty()).collect::<Vec<_>>().join(", ")
                )
            }
            TypeError::PartialUnknownParameter(name, args, _) => {
                format!("No signature of '{}' has the parameter(s): {}", name, args.join(", "))
            }
            TypeError::OverlappingOverloads(e)
            | TypeError::AmbiguousCall(e)
            | TypeError::UnionNeedsOneOverload(e)
            | TypeError::AnyNeedsTurbofish(e)
            | TypeError::PartialNeedsTurbofish(e)
            | TypeError::PartialLift(e)
            | TypeError::DotFieldRead(e)
            | TypeError::UndispatchableUnion(e)
            | TypeError::InterfaceMismatch(e)
            | TypeError::InterfaceDeclaration(e) => format!("{}. {}", e.text, e.help),
            TypeError::PartialCapture(argument, hole, _) => {
                format!(
                    "The value of '{argument}' reads '{hole}', which is also a parameter left open; \
                     bind it to another name first."
                )
            }
            TypeError::UntypedFunctionArity(name, expected, got, _) => {
                format!(
                    "'{}' is an untyped R function taking {} argument(s), called with {}.",
                    name, expected, got
                )
            }
            TypeError::InvalidRefinement(msg, _) | TypeError::UnsatisfiableRefinement(msg, _) => msg.clone(),
            TypeError::ConflictingBound(id, b1, b2, _) => {
                format!(
                    "'{}' is bounded by both '{}' and '{}' in the same signature.",
                    id, b1, b2
                )
            }
            TypeError::BoundCollidesWithGeneric(id, _) => {
                format!(
                    "'{}' is used both as a free generic and as a bound id (`I@{}`).",
                    id, id
                )
            }
            TypeError::IdBoundToTwoTypes(id, t1, _, t2, _) => {
                format!("'{}' is bound to '{}' and then to '{}' in the same call.", id, t1, t2)
            }
            TypeError::FieldAccessOnNonRecord(field, typ, _) => {
                format!("Cannot access field '{}': type {} is not a record", field, typ)
            }
            TypeError::SpreadNonRecord(typ, _) => {
                format!("Cannot spread a value of type {}: only records can be spread", typ)
            }
            TypeError::NotAvailableOnTarget(e) => {
                format!("`{}` is not available on target `{}`: {}", e.root, e.target, e.reason)
            }
            TypeError::NotExportable(e) => {
                format!(
                    "`{}` cannot be exported through extendr: {} ({})",
                    e.name, e.position, e.reason
                )
            }
            TypeError::RecordReturnNotCaller(t1, t2) => format!(
                "This function must return the caller's record, received a new {} (declared {})",
                t2.pretty(),
                t1.pretty()
            ),
            TypeError::ExactMismatch(t1, t2) => format!("{} is not {}", t2.pretty(), t1.pretty()),
            TypeError::TargetDeclarationViolated(e) => format!(
                "`{}` is declared `@target({})` but is not available on `{}`: {}",
                e.name,
                e.declared.iter().map(|t| t.name()).collect::<Vec<_>>().join(", "),
                e.target,
                e.reason
            ),
        }
    }
}

/// Default file data when source is not available
fn default_file_data() -> (String, String) {
    ("std.ty".to_string(), String::new())
}

/// Returns (file_data, (offset, span_len)) — both clamped so miette never goes OutOfBounds.
/// When the source text is empty (e.g. a stdlib type with no user-file location), returns (0, 0).
fn safe_file_pos(help_data: &HelpData, span_len: usize) -> ((String, String), (usize, usize)) {
    let (file, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
    if text.is_empty() {
        return ((file, text), (0, 0));
    }
    let offset = help_data.get_offset().min(text.len().saturating_sub(1));
    let safe_len = span_len.min(text.len() - offset);
    ((file, text), (offset, safe_len))
}

/// Like `safe_file_pos`, spanning the node's whole source range (`offset..end`)
/// minus the trailing whitespace the parser consumes after a token.
fn node_file_pos(help_data: &HelpData) -> ((String, String), (usize, usize)) {
    let ((file, text), (offset, _)) = safe_file_pos(help_data, 0);
    let end = help_data.get_end().clamp(offset, text.len());
    let len = text.get(offset..end).map_or(0, |s| s.trim_end().len());
    ((file, text), (offset, len))
}

fn operator_not_defined(name: &str, operand: Option<&str>) -> String {
    match operand {
        Some(typ) => format!("Operator `{name}` is not defined for `{typ}`."),
        None => format!("Operator `{name}` is not defined."),
    }
}

// main
impl ErrorMsg for TypeError {
    fn display(self) -> String {
        let msg: Result<()> = match self {
            TypeError::OperatorNotDefined(name, operand, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(operator_not_defined(&name, operand.as_deref()))
                    .pos_text("Not defined in this scope")
                    .help(format!(
                        "Define it with: let `{name}` <- fn(a: ..., b: ...): ... {{ ... }};"
                    ))
                    .build()
            }
            TypeError::OperatorArity(name, found, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Operator `{name}` must take exactly 2 parameters, found {found}."
                    ))
                    .pos_text("Defined here")
                    .help("An operator has a left and a right operand, neither with a default value.")
                    .build()
            }
            TypeError::FunctionNotFound(var) => {
                let (file_name, text) = var
                    .get_file_name_and_text()
                    .unwrap_or_else(|| ("std.ty".to_string(), String::new()));
                SingleBuilder::new(file_name, text)
                    .pos((var.get_help_data().get_offset(), 0))
                    .text(format!(
                        "Function {}<{}> not defined in this scope.",
                        var.get_name(),
                        var.get_type().pretty()
                    ))
                    .pos_text("Not defined in this scope")
                    .build()
            }
            TypeError::AliasNotFound(typ) => {
                let (file_name, text) = typ
                    .get_file_name_and_text()
                    .unwrap_or_else(|| ("".to_string(), "".to_string()));
                SingleBuilder::new(file_name, text)
                    .pos((typ.get_help_data().get_offset(), 0))
                    .text(format!("Alias {} not defined in this scope.", typ.pretty()))
                    .pos_text("Not defined in this scope")
                    .build()
            }
            TypeError::AliasNotImported(name, module, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "'{}' is defined in module '{}' but not imported here",
                        name, module
                    ))
                    .pos_text(format!("'{}' is not in scope", name))
                    .help(format!(
                        "Add `use {}::{};` or `use {}::*;` to import it.",
                        module, name, module
                    ))
                    .build()
            }
            TypeError::VariableNotImported(name, module, is_public, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                let help = if is_public {
                    format!("Add `use {}::{};` or `use {}::*;` to import it.", module, name, module)
                } else {
                    format!(
                        "It's declared without `@pub`/`@export` in '{}', so mark it public first, \
                         then add `use {}::{};` to import it.",
                        module, module, name
                    )
                };
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "'{}' is defined in module '{}' but not imported here",
                        name, module
                    ))
                    .pos_text(format!("'{}' is not in scope", name))
                    .help(help)
                    .build()
            }
            TypeError::AliasMissingGenerics(name, generics, typ) => {
                let generics_str = generics.join(", ");
                let (file_name, text) = typ
                    .get_file_name_and_text()
                    .unwrap_or_else(|| ("std.ty".to_string(), "".to_string()));
                SingleBuilder::new(file_name, text)
                    .pos((typ.get_help_data().get_offset(), 0))
                    .text(format!("The alias {} isn't catching every generics.", name))
                    .pos_text(format!(
                        "You should write `type {}<{}> <- ...;` instead.",
                        name, generics_str
                    ))
                    .help("If you don't want them as a parameter, you can replace them with `Any`.")
                    .build()
            }
            TypeError::Let(t1, t2) => {
                let help_data1 = t1.get_help_data();
                let help_data2 = t2.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("type {} doesn't match type {}", t1.pretty(), t2.pretty()))
                    .pos_text1(format!("Expected {}", t1.pretty()))
                    .pos_text2(format!("Received {}", t2.pretty()))
                    .build()
            }
            TypeError::Param(t1, t2) => {
                let help_data1 = t1.get_help_data();
                let help_data2 = t2.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("type {} doesn't match type {}", t1.pretty(), t2.pretty()))
                    .pos_text1(format!("Expected {}", t1.pretty()))
                    .pos_text2(format!("Received {}", t2.pretty()))
                    .build()
            }
            TypeError::GenericPatternMatch(t1, t2) => {
                let help_data1 = t1.get_help_data();
                let help_data2 = t2.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("can't pattern match {{{} => {}}}", t1.pretty2(), t2.pretty2()))
                    .pos_text1(format!("{} should be a generic variable", t1.pretty2()))
                    .pos_text2(format!("Substitution type: {}", t2.pretty2()))
                    .build()
            }
            TypeError::UnmatchingReturnType(t1, t2) => {
                let help_data1 = t1.get_help_data();
                let help_data2 = t2.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!(
                        "The output type of the function don't match it's type annotation\nExpected: {}\nFound: {}",
                        t1.pretty(),
                        t2.pretty()
                    ))
                    .pos_text1(format!("Expected {}", t1.pretty()))
                    .pos_text2(format!("Received {}", t2.pretty()))
                    .build()
            }
            TypeError::UndefinedFunction(fun) => {
                let help_data = fun.get_help_data();
                let (file_name, text) = help_data
                    .get_file_data()
                    .unwrap_or_else(|| ("std.ty".to_string(), "".to_string()));
                let res = SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text("The function doesn't exist");

                res.build()
            }
            TypeError::UndefinedVariable(var) => {
                let help_data = var.get_help_data();
                let var2 = match Var::from_language(var) {
                    Some(v) => v,
                    None => return "Undefined variable".to_string(),
                };
                let (file_name, text) = help_data
                    .get_file_data()
                    .unwrap_or_else(|| ("std.ty".to_string(), "".to_string()));
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .pos_text(format!("Undefined variable '{}'", var2.get_name()))
                    .text(format!("Undefined variable '{}'", var2.get_name()))
                    .help({
                        let mut help = format!(
                            "- Check the orthograph \n- if it's a function check if it's defined for the given type {}",
                            var2.get_type()
                        );
                        // TypR variables start in lowercase: a capitalised name is
                        // most likely the head of a dotted R name (`Sys.sleep`).
                        if var2.get_name().chars().next().is_some_and(|c| c.is_uppercase()) {
                            help.push_str(&format!(
                                "\n- if `{}` starts an R name such as `{}.f`, `.` is TypR's call-chain operator: declare it with `@extern(r = \"{}.f\") {}_f: (...) -> T;` and call `{}_f(...)`",
                                var2.get_name(),
                                var2.get_name(),
                                var2.get_name(),
                                var2.get_name().to_lowercase(),
                                var2.get_name().to_lowercase(),
                            ));
                        }
                        help
                    })
                    .build()
            }
            TypeError::ImmutableVariable(var_assign, var) => {
                let var = var.clone().set_type(var.get_type().generalize());
                let help_data1 = var_assign.get_help_data();
                let help_data2 = var.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("The variable {} is immutable", var))
                    .pos_text1(format!("Forbidden assignation to {}", var))
                    .pos_text2(format!("{} defined with 'let' (=immutable) here", var))
                    .help("Try to replace the 'let' keyword by the 'mut' keyword")
                    .build()
            }
            TypeError::PrivateVariable(var_used, var) => {
                let var = var.clone().set_type(var.get_type().generalize());
                let help_data1 = var_used.get_help_data();
                let help_data2 = var.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("The variable {} is private", var))
                    .pos_text1(format!("Forbidden access to {} which is private", var))
                    .pos_text2(format!("{} defined as private (without 'pub') here", var))
                    .help("Try to add the 'pub' keyword befor the 'let' keyword")
                    .build()
            }
            TypeError::FieldNotFound((name, h), typ) => {
                let help_data1 = h;
                let help_data2 = typ.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("{} doesn't have a field '{}'", typ.pretty(), name))
                    .pos_text1(format!("Field '{}' doesn't exist", name))
                    .pos_text2(format!("Type {} defined here", typ.pretty()))
                    .build()
            }
            TypeError::WrongExpression(help_data) => {
                let ((file_name, text), pos) = node_file_pos(&help_data);
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text("This expression doesn't type-check")
                    .pos_text("Unexpected expression here")
                    .build()
            }
            TypeError::WrongIndexing(t1, t2) => {
                let help_data1 = t1.get_help_data();
                let help_data2 = t2.get_help_data();
                let ((file_name1, text1), pos1) = safe_file_pos(&help_data1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&help_data2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text("Wrong indexing".to_string())
                    .pos_text1(format!("{} Can't be indexed", t1.pretty2()))
                    .pos_text2(format!("Has a bigger dimension {}", t2.pretty2()))
                    .build()
            }
            TypeError::InterfaceReturnOnly(typ) => {
                let help_data = typ.get_help_data();
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Interface '{}' appears only in return position.", typ.pretty()))
                    .pos_text("Interface type used as existential return")
                    .help(
                        "An interface in return position (without a matching parameter) \
                         acts as an existential type, which is not supported. \
                         Use an opaque type to hide the implementation: `opaque MyType <- ...`.",
                    )
                    .build()
            }
            TypeError::UnknownTypeConstructor(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "'{}' is used as a record constructor but is not declared",
                        name
                    ))
                    .pos_text("Undeclared type constructor")
                    .help(format!("Declare it first: `typeconstructor {}[N] record;`", name))
                    .build()
            }
            TypeError::DuplicateField(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Field '{}' is provided more than once", name))
                    .pos_text("Duplicate field")
                    .build()
            }
            TypeError::MissingField(name, typ, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Field '{}' of type {} is missing in this constructor call",
                        name,
                        typ.pretty()
                    ))
                    .pos_text(format!("Missing field '{}'", name))
                    .help("Provide it explicitly, or spread it from another value of the same type with `..source`.")
                    .build()
            }
            TypeError::SpreadTypeMismatch(expected, found, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Spread source has type {} but {} was expected",
                        found.pretty(),
                        expected.pretty()
                    ))
                    .pos_text("Spread source type mismatch")
                    .help("The `..source` value must have exactly the same alias as the constructed type.")
                    .build()
            }
            TypeError::InvalidTypeOperatorDomain(message, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(message.clone())
                    .pos_text("Invalid operand for this type-level operator")
                    .build()
            }
            TypeError::EmbedNonRecord(name, typ, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Cannot embed non-record type '{}' in field '{}'",
                        typ.pretty(),
                        name
                    ))
                    .pos_text("Embedded type must have kind Record")
                    .help("Only record-kinded types (`list { ... }` aliases) can be embedded with `field: @Type`.")
                    .build()
            }
            TypeError::EmbedCollision(name, fields, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Function '{}' is provided by multiple embeddings: {}",
                        name,
                        fields.join(", ")
                    ))
                    .pos_text("Embedding collision")
                    .help("Rename or remove one of the conflicting embedded fields.")
                    .build()
            }
            TypeError::EmbedConflict(name, type_name, field, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Function '{}' already defined in '{}' through embedded field '{}'",
                        name, type_name, field
                    ))
                    .pos_text("Conflicts with an inherited embedded function")
                    .help("No implicit shadowing is allowed between an explicit definition and an embedded function.")
                    .build()
            }
            TypeError::KindMismatch(expected, actual, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "This generic is used as kind `{}` here, but as kind `{}` elsewhere in the same signature",
                        actual, expected
                    ))
                    .pos_text(format!("Expected kind `{}`", expected))
                    .help("A generic name must denote the same kind everywhere in a single function signature.")
                    .build()
            }
            TypeError::UnknownTypeName(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Type {} not defined in this scope.", name))
                    .pos_text("Not a type")
                    .help("The built-in types are `int`, `num`, `char` and `bool`; the name of a type alias starts with a capital letter.")
                    .build()
            }
            TypeError::ContractBody(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("`{}` is defined in a contract file.", name))
                    .pos_text("A definition")
                    .help("A contract file holds types, `@name: type;` signatures and `Test {}` blocks. Write the body in TypR/.")
                    .build()
            }
            TypeError::ContractModuleMissing(module, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("The contract describes module `{}`, and TypR/ has no such module.", module))
                    .pos_text("Described here")
                    .help(format!(
                        "Add TypR/{module}.ty and `mod {module};` in TypR/main.ty, or an inline `module {module} {{ … }}`."
                    ))
                    .build()
            }
            TypeError::ContractPrivate(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("`{}` is promised by the contract, and it is not public.", name))
                    .pos_text("Promised here")
                    .help("Add `@pub` before its `let`: a promise is part of the module's API.")
                    .build()
            }
            TypeError::ContractImport(import, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("`{}` imports a module in a contract file.", import))
                    .pos_text("An import")
                    .help("Modules are resolved in TypR/, so a contract file cannot import one. It sees the types of every other contract file without importing them; declare the types it needs in spec/.")
                    .build()
            }
            TypeError::ContractRedeclared(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Type {} is already declared by a contract file.", name))
                    .pos_text("Declared again here")
                    .help("A type declared in spec/*.spec.ty is in scope in TypR/; use it without declaring it.")
                    .build()
            }
            TypeError::ContractMissing(name, typ, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("The contract promises `{}`, and TypR/ does not define it.", name))
                    .pos_text(format!("Promised: {}", typ.pretty()))
                    .help("In a contract file, `@name: type;` means the project defines `name` with exactly that signature.")
                    .build()
            }
            TypeError::ContractMismatch(name, promised, found, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("`{}` does not match its contract.", name))
                    .pos_text(format!("Promised {}, defined as {}", promised.pretty(), found.pretty()))
                    .help("The signature must be exactly the one in the contract. Change the code; a contract change is made by a human in spec/.")
                    .build()
            }
            TypeError::SelfOutsideContext(help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text("Self is not defined in this context".to_string())
                    .pos_text("Self has no anchoring parameter")
                    .help("Self:{ ... } must appear inside a function body and include a `...base` spread (e.g. `Self:{ x = 1, ...a }`).")
                    .build()
            }
            TypeError::NonTrailingDefaultParam(name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Parameter '{}' has no default value, but appears after a parameter that does",
                        name
                    ))
                    .pos_text("Missing default value")
                    .help("Once a parameter has a default value, every parameter after it must also have one.")
                    .build()
            }
            TypeError::PrivateImport(member, module, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("'{}' is private in module '{}'", member, module))
                    .pos_text(format!("'{}' is not public", member))
                    .help(format!(
                        "Add `@pub` or `@export` before the declaration of '{}' in '{}'",
                        member, module
                    ))
                    .build()
            }
            TypeError::CircularModuleDependency { module_name, help_data } => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Circular module dependency: '{}' is currently being type-checked",
                        module_name
                    ))
                    .pos_text("Cyclic module import")
                    .help(
                        "Module A cannot import from module B while B's body is already being \
                         type-checked (directly or transitively). Break the cycle by moving the \
                         shared definitions into a third module.",
                    )
                    .build()
            }
            TypeError::InterfaceNotSatisfied(concrete, interface, missing, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Type {} does not implement interface {}",
                        concrete.pretty(),
                        interface.pretty()
                    ))
                    .pos_text(format!(
                        "missing function{}: {}",
                        if missing.len() > 1 { "s" } else { "" },
                        missing.join(", ")
                    ))
                    .help(format!(
                        "Add {} to {} (or to a value passed where this interface is required).",
                        missing
                            .iter()
                            .map(|m| format!("`{}`", m))
                            .collect::<Vec<_>>()
                            .join(", "),
                        concrete.pretty()
                    ))
                    .build()
            }
            TypeError::IncompatibleInterfaceMethod(name, expected, found, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Function {} has incompatible signature", name))
                    .pos_text(format!(
                        "expected: {}\nfound:    {}",
                        expected.pretty(),
                        found.pretty()
                    ))
                    .help("Parameters must be contravariant and the return type covariant with the interface's declared signature.")
                    .build()
            }
            TypeError::NonExhaustiveMatch(missing, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                let (title, label, help) = match &missing {
                    MissingBranches::Variants(names) => (
                        "This match doesn't cover every variant".to_string(),
                        format!(
                            "Missing variant{}: {}",
                            if names.len() > 1 { "s" } else { "" },
                            names.join(", ")
                        ),
                        "Add an arm for each missing variant, or a catch-all `_ => ...` branch.",
                    ),
                    MissingBranches::Values { open, .. } => (
                        missing.message(),
                        "This match is not exhaustive".to_string(),
                        if open.is_empty() {
                            "Add a branch for each missing value, or a catch-all `_ => ...` branch."
                        } else {
                            "Add a catch-all `_ => ...` branch."
                        },
                    ),
                };
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(title)
                    .pos_text(label)
                    .help(help)
                    .build()
            }
            TypeError::PatternTypeMismatch(pattern, typ, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "Pattern {} can never match value of type {}",
                        pattern,
                        typ.pretty()
                    ))
                    .pos_text("This pattern's shape is incompatible with the scrutinee's type")
                    .build()
            }
            TypeError::DuplicateMatchBranch(literal, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Branch {} is repeated", literal))
                    .pos_text("This branch can never run")
                    .build()
            }
            TypeError::NonScalarLiteralPattern(typ, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("A literal pattern needs a scalar, found {}", typ.pretty()))
                    .pos_text("\"Equals\" has no single answer for a vector")
                    .build()
            }
            TypeError::UnsupportedPattern(pattern, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("Unsupported match pattern: {}", pattern))
                    .pos_text("This pattern shape isn't supported")
                    .help("Bind a plain variable name here instead; nested destructuring inside this position isn't implemented yet.")
                    .build()
            }
            TypeError::AliasArityMismatch(name, expected, found, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "{} expects {} type argument{}, found {}",
                        name,
                        expected,
                        if expected > 1 { "s" } else { "" },
                        found
                    ))
                    .pos_text("Wrong number of type arguments here")
                    .help(format!(
                        "Provide exactly {} type argument{} to `{}`.",
                        expected,
                        if expected > 1 { "s" } else { "" },
                        name
                    ))
                    .build()
            }
            TypeError::LoopControlOutsideLoop(keyword, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("'{}' used outside of a loop", keyword))
                    .pos_text(format!("'{}' has no enclosing loop", keyword))
                    .help("break/next are only valid inside the body of a loop/while/for.")
                    .build()
            }
            TypeError::DataFrameColumnNotVector(name, typ, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "DataFrame column '{}' must be a vector, found {}",
                        name,
                        typ.pretty()
                    ))
                    .pos_text("This column isn't vector-shaped")
                    .help("Every DataFrame column must be a vector (e.g. `[1, 2, 3]`).")
                    .build()
            }
            TypeError::DataFrameColumnLengthMismatch(name1, len1, name2, len2, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "DataFrame columns have mismatched lengths: '{}' has {}, '{}' has {}",
                        name1, len1, name2, len2
                    ))
                    .pos_text("Column lengths must all match")
                    .help("Every column in a DataFrame literal must have the same length.")
                    .build()
            }
            TypeError::TagFieldConstructorNotSupported(variant_name, union_name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!(
                        "'{}' is a tag of union '{}'; it can't be constructed with `:{{ field = val }}` syntax",
                        variant_name, union_name
                    ))
                    .pos_text("Tag constructors take a single positional payload, not named fields")
                    .help(format!(
                        "Use `.{}(value)` instead (e.g. `.{}(:{{ ... }})` if the payload is itself a record).",
                        variant_name, variant_name
                    ))
                    .build()
            }
            TypeError::UnknownUnionVariant(variant_name, union_name, help_data) => {
                let (file_name, text) = help_data.get_file_data().unwrap_or_else(default_file_data);
                SingleBuilder::new(file_name, text)
                    .pos((help_data.get_offset(), 0))
                    .text(format!("'{}' is not a variant of union '{}'", variant_name, union_name))
                    .pos_text("Unknown variant")
                    .help(format!("Check the variants declared by `type {} <- ...;`.", union_name))
                    .build()
            }
            TypeError::NoMatchingSignature(name, arg_types, signatures, lifting, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, name.len());
                let args_pretty = arg_types.iter().map(|t| t.pretty()).collect::<Vec<_>>().join(", ");
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!("No signature of function '{}' matches this call.", name))
                    .pos_text(format!(
                        "Called with {} argument(s): ({})",
                        arg_types.len(),
                        args_pretty
                    ))
                    .help(format!(
                        "'{}' exists but none of its signature(s) accepts these arguments:\n    {}{}",
                        name,
                        signatures.join("\n    "),
                        lifting.map(|help| format!("\n{help}")).unwrap_or_default()
                    ))
                    .build()
            }
            TypeError::UntypedFunctionArity(name, expected, got, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, name.len());
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!(
                        "'{}' is an untyped R function taking {} argument(s), called with {}.",
                        name, expected, got
                    ))
                    .pos_text(format!("Called with {} argument(s) here", got))
                    .help("Its body is not type-checked; only the number of arguments is.")
                    .build()
            }
            TypeError::PartialUnknownParameter(name, args, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!(
                        "No signature of '{}' has the parameter(s): {}",
                        name,
                        args.join(", ")
                    ))
                    .pos_text("In this partial application")
                    .help("Each fixed argument must name a parameter of the function.")
                    .build()
            }
            TypeError::OverlappingOverloads(e)
            | TypeError::AmbiguousCall(e)
            | TypeError::UnionNeedsOneOverload(e)
            | TypeError::AnyNeedsTurbofish(e)
            | TypeError::PartialNeedsTurbofish(e)
            | TypeError::PartialLift(e)
            | TypeError::DotFieldRead(e)
            | TypeError::UndispatchableUnion(e)
            | TypeError::InterfaceMismatch(e)
            | TypeError::InterfaceDeclaration(e) => {
                let (file_data, pos) = safe_file_pos(&e.help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(e.text)
                    .pos_text(e.label)
                    .help(e.help)
                    .build()
            }
            TypeError::PartialCapture(argument, hole, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!(
                        "The value of '{argument}' reads '{hole}', which is also a parameter left open."
                    ))
                    .pos_text("In this partial application")
                    .help(format!(
                        "Bind the outer value to another name first, e.g. `let {hole}_value <- {hole};`."
                    ))
                    .build()
            }
            TypeError::InvalidRefinement(msg, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(msg)
                    .pos_text("This refinement does not apply to that type")
                    .help(
                        "`length(n)` refines vectors (`[T] & length(n)`); `(> c)` and `(< c)` refine `int` and `num`.",
                    )
                    .build()
            }
            TypeError::UnsatisfiableRefinement(msg, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(msg)
                    .pos_text("No value can have this type")
                    .help("Its properties contradict each other; relax one of them.")
                    .build()
            }
            TypeError::ConflictingBound(id, b1, b2, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!("'{}' is bounded by both '{}' and '{}'", id, b1, b2))
                    .pos_text(format!("'{}' already bounded by '{}'", id, b1))
                    .help("One id names one type, so it can satisfy only one interface here. Use a different id for the second bound.")
                    .build()
            }
            TypeError::FieldAccessOnNonRecord(field, typ, help_data) => {
                let ((file_name, text), pos) = safe_file_pos(&help_data, field.len());
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!("Cannot access field '{}': type {} is not a record", field, typ))
                    .pos_text(format!("{} has no field '{}'", typ, field))
                    .help("`$` reads a field of a record (`list { ... }`), a module or a data frame.")
                    .build()
            }
            TypeError::TagWithoutValue {
                bare_names,
                non_tag_names,
                union_type,
                help_data,
            } => {
                let ((file_name, text), pos) = safe_file_pos(&help_data, 5);
                if bare_names.len() == 1 && non_tag_names.is_empty() && matches!(union_type, Type::Tag(_, _, _)) {
                    let name = bare_names[0].trim_start_matches('.');
                    SingleBuilder::new(file_name, text)
                        .pos(pos)
                        .text(format!("`.{}` carries no value", name))
                        .pos_text(format!("`.{}` is a bare tag", name))
                        .help("a bare tag has nothing to read; test it with `match` instead")
                        .build()
                } else if !bare_names.is_empty() {
                    let shown = bare_names
                        .iter()
                        .map(|n| format!("`.{}` carries no value", n.trim_start_matches('.')))
                        .collect::<Vec<_>>()
                        .join("; ");
                    SingleBuilder::new(file_name, text)
                        .pos(pos)
                        .text(format!("not every variant of {} carries a value", union_type.pretty()))
                        .pos_text(shown)
                        .help("match o { .Some(n) => n, .None => ... }")
                        .build()
                } else {
                    let shown = non_tag_names
                        .iter()
                        .map(|t| format!("`{}` is not a tag", t.pretty()))
                        .collect::<Vec<_>>()
                        .join("; ");
                    SingleBuilder::new(file_name, text)
                        .pos(pos)
                        .text(format!(
                            "`$value` reads a tag, and {} is not only tags",
                            union_type.pretty()
                        ))
                        .pos_text(shown)
                        .help("match m { .Aa(n) => ..., c as char => ... }")
                        .build()
                }
            }
            TypeError::InvalidStateLift(reason, help_data) => {
                let ((file_name, text), pos) = safe_file_pos(&help_data, 5);
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!("Invalid State embedding: {}", reason))
                    .pos_text("this directive cannot be applied")
                    .help("Lifted methods have the shape `fn(self: T, ...): T`, on a concrete `State<T>`.")
                    .build()
            }
            TypeError::StateLiftCollision(name, reason, help_data) => {
                let ((file_name, text), pos) = safe_file_pos(&help_data, 5);
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!("Cannot lift '{}' onto the State: {}", name, reason))
                    .pos_text("name collision")
                    .help("Rename the function, or list the methods to lift: `embed State<T>::{a, b};`.")
                    .build()
            }
            TypeError::TagValueReadOnly(help_data) => {
                let ((file_name, text), pos) = safe_file_pos(&help_data, 5);
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text("the value of a tag is read-only")
                    .pos_text("build a new tag instead")
                    .help("build a new tag instead: .Personne(\"Paul\")")
                    .build()
            }
            TypeError::NotAvailableOnTarget(e) => {
                let ((file_name, text), pos) = node_file_pos(&e.use_site);
                let only_on = if e.offender_targets.is_empty() {
                    "not available on any target".to_string()
                } else {
                    format!(
                        "only available on {}",
                        e.offender_targets
                            .iter()
                            .map(|t| format!("`{}`", t))
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                };
                let mut help = String::new();
                let path = std::iter::once(&e.root)
                    .chain(e.chain.iter())
                    .map(|n| format!("`{}`", n))
                    .collect::<Vec<_>>()
                    .join(" -> ");
                help.push_str(&format!("{} {}\n", path, e.reason));
                help.push_str(&format!(
                    "Give `{}` an implementation for `{}` with `@extern({} = \"...\")`, or restrict `{}` with `@target(...)`",
                    e.chain.last().unwrap_or(&e.offender),
                    e.target,
                    e.target,
                    e.root
                ));
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!("`{}` is not available on target `{}`", e.root, e.target))
                    .pos_text(format!("`{}` is {}", e.offender, only_on))
                    .help(help)
                    .build()
            }
            TypeError::RecordReturnNotCaller(declared, found) => {
                let ((file_name1, text1), pos1) = safe_file_pos(&declared.get_help_data(), 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&found.get_help_data(), 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!(
                        "This function must return the caller's record, received a new {}",
                        found.pretty()
                    ))
                    .pos_text1(
                        "the return type is tied to the parameter: it is whatever record the caller passed"
                            .to_string(),
                    )
                    .pos_text2(format!(
                        "a new {}: the caller's other fields are lost",
                        found.pretty()
                    ))
                    .help(format!(
                        "copy the parameter and override its fields (`list(...x, a = 2)`), or, to return a plain new record, declare `: exact {}`",
                        declared.pretty()
                    ))
                    .build()
            }
            TypeError::ExactMismatch(expected, found) => {
                let ((file_name1, text1), pos1) = safe_file_pos(&expected.get_help_data(), 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&found.get_help_data(), 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!(
                        "Type {} is not {}: it may carry other fields",
                        found.pretty(),
                        expected.pretty()
                    ))
                    .pos_text1(format!("Expected {}", expected.pretty()))
                    .pos_text2(format!("Received {}, which is open", found.pretty()))
                    .help("an `exact` record has exactly the listed fields; build it from a record literal")
                    .build()
            }
            TypeError::NotExportable(e) => {
                // The signature is on the definition's first line; its span runs to the end of
                // the body.
                let ((file_name, text), (offset, _)) = safe_file_pos(&e.site, 0);
                let line = text[offset..].find('\n').unwrap_or(text.len() - offset);
                let pos = (offset, line);
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!("`{}` cannot be exported through extendr", e.name))
                    .pos_text(format!("{}: {}", e.position, e.reason))
                    .help("Only `int`, `num`, `bool`, `char` (and their `| na` forms), vectors of those and records of those cross into R. Export a wrapper taking the payload as a record, and build the union inside.")
                    .build()
            }
            TypeError::TargetDeclarationViolated(e) => {
                let ((file_name, text), pos) = safe_file_pos(&e.declared_site, "@target".len());
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!(
                        "`{}` is declared `@target({})` but is not available on `{}`",
                        e.name,
                        e.declared.iter().map(|t| t.name()).collect::<Vec<_>>().join(", "),
                        e.target
                    ))
                    .pos_text("declared here")
                    .help(e.reason.to_string())
                    .build()
            }
            TypeError::SpreadNonRecord(typ, help_data) => {
                let ((file_name, text), pos) = node_file_pos(&help_data);
                SingleBuilder::new(file_name, text)
                    .pos(pos)
                    .text(format!(
                        "Cannot spread a value of type {}: only records can be spread",
                        typ
                    ))
                    .pos_text(format!("this is a {}", typ))
                    .help("`...e` copies the fields of a record (`list { ... }`) into the one being built.")
                    .build()
            }
            TypeError::IdBoundToTwoTypes(id, t1, h1, t2, h2) => {
                let ((file_name1, text1), pos1) = safe_file_pos(&h1, 0);
                let ((file_name2, text2), pos2) = safe_file_pos(&h2, 1);
                DoubleBuilder::new(file_name1, text1, file_name2, text2)
                    .pos1(pos1)
                    .pos2(pos2)
                    .text(format!("'{}' is bound to '{}' and then to '{}' in the same call", id, t1, t2))
                    .pos_text1(format!("'{}' is '{}' here", id, t1))
                    .pos_text2(format!("but '{}' here", t2))
                    .help(format!(
                        "Every parameter declared `@{}` must receive the same type. Give the parameters different ids (`@A`, `@B`) if they may differ.",
                        id
                    ))
                    .build()
            }
            TypeError::BoundCollidesWithGeneric(id, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, 1);
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!("'{}' is both a free generic and a bound id", id))
                    .pos_text("Bound id clashes with a generic of the same name")
                    .help("Rename one of them: generics and `I@Id` ids share one namespace within a signature.")
                    .build()
            }
            TypeError::NoDispatchImplementation(name, forced_type, available, help_data) => {
                let (file_data, pos) = safe_file_pos(&help_data, name.len());
                let available_pretty = available.iter().map(|t| t.pretty()).collect::<Vec<_>>().join(", ");
                SingleBuilder::new(file_data.0, file_data.1)
                    .pos(pos)
                    .text(format!(
                        "No implementation of '{}' for forced type '{}'.",
                        name,
                        forced_type.pretty()
                    ))
                    .pos_text(format!("Forced to '{}' here", forced_type.pretty()))
                    .help(format!(
                        "'{}' exists but has no implementation for this type; available: {}",
                        name, available_pretty
                    ))
                    .build()
            }
        };
        msg.map_or_else(|e| format!("{:?}", e), |_| String::new())
    }
}

#[cfg(test)]
mod code_tests {
    use std::collections::HashSet;

    /// Slices out the body of `fn <fn_name>` by brace-counting from the first `{`.
    fn extract_fn_body<'a>(src: &'a str, fn_name: &str) -> &'a str {
        let needle = format!("fn {fn_name}(");
        let start = src.find(&needle).unwrap_or_else(|| panic!("fn {fn_name} not found"));
        let rest = &src[start..];
        let brace_start = rest.find('{').unwrap();
        let mut depth = 0i32;
        for (i, c) in rest[brace_start..].char_indices() {
            match c {
                '{' => depth += 1,
                '}' => {
                    depth -= 1;
                    if depth == 0 {
                        return &rest[brace_start..brace_start + i + 1];
                    }
                }
                _ => {}
            }
        }
        panic!("unbalanced braces in fn {fn_name}");
    }

    /// Extracts every quoted string literal shaped like a stable error code
    /// (one uppercase letter + 3 digits, e.g. `T012`).
    fn extract_codes(src: &str) -> Vec<String> {
        let mut codes = Vec::new();
        let mut in_string = false;
        let mut current = String::new();
        for c in src.chars() {
            if c == '"' {
                if in_string {
                    if current.len() == 4
                        && current.chars().next().is_some_and(|c| c.is_ascii_uppercase())
                        && current[1..].chars().all(|d| d.is_ascii_digit())
                    {
                        codes.push(current.clone());
                    }
                    current.clear();
                } else {
                    current.clear();
                }
                in_string = !in_string;
            } else if in_string {
                current.push(c);
            }
        }
        codes
    }

    #[test]
    fn type_error_codes_are_unique_and_cover_every_variant() {
        let src = include_str!("type_error.rs");
        let body = extract_fn_body(src, "code");
        let arm_count = body.matches("=>").count();
        let codes = extract_codes(body);

        assert_eq!(
            codes.len(),
            arm_count,
            "every match arm in TypeError::code() must return a literal `T0xx` code"
        );

        let unique: HashSet<&String> = codes.iter().collect();
        assert_eq!(
            codes.len(),
            unique.len(),
            "duplicate TypeError codes found: {:?}",
            codes
        );

        for code in &codes {
            assert!(code.starts_with('T'), "TypeError code must start with 'T': {code}");
        }
    }
}
