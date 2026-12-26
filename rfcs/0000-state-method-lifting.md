# RFC 0000: Embedded State method lifting

- **Status:** Draft
- **RFC PR:** 
- **Start date:** 2026-12-26

## Summary

Add an opt-in directive that lifts methods of a wrapped type `T` onto `State<T>`, so that a mutable `State<Personne>` can expose `Personne` methods without changing how ordinary `State` values work. A lifted method whose underlying signature is `fn(self: T, ...args): T` is desugared to an in-place `update` of the state. The directive is explicit and scoped, in the spirit of record `embed`, but specific to `State`'s mutable/reference semantics.

Proposed surface syntax:

```typr
embed State<Personne>::*;                         // lift all eligible methods
embed State<Personne>::{annee_prochaine, annees_suivantes}; // selective
```

## Motivation

`State<T>` is TypR's built-in shared mutable cell (backed by an R environment). Today, using a domain method on a state requires manually threading through `get`/`update`:

```typr
type Personne <- list { nom: char, age: int };

let annee_prochaine <- fn(self: Personne): Personne {
  self$age <- self$age + 1;
  self
};

let annees_suivantes <- fn(self: Personne, annees: int): Personne {
  self$age <- self$age + annees;
  self
};

let jean <- Personne:{ nom: "Jean", age: 25 }.state();

jean.update(annee_prochaine);
jean.update(\annees_suivantes(annees = 5));
let p <- jean.get().annee_prochaine(); // read + transform, no mutation
```

This is explicit and correct, but repetitive when a type has many `T -> T` methods. The existing record `embed` mechanism does not apply:

- `embed` only forwards between record types and rebuilds a new record immutably (`A:{ champ = f(self$champ, ...), ...self }`).
- `State<T>` is not a user-declared record; it is a built-in mutable container (`state/get/set/update/version/map/derive`).
- Forwarding must preserve reference-mutation semantics, not record reconstruction.

A global/implicit lifting (like vector lifting) would add resolution weight and interact badly with dispatch/interface/closure inference. The goal is an opt-in mechanism, with the same "no hidden shadowing / explicit composition" feel as record embedding, that keeps classic `State<T>` untouched.

## Guide-level explanation

A programmer opts in per concrete state type:

```typr
type Personne <- list { nom: char, age: int };

let annee_prochaine <- fn(self: Personne): Personne {
  self$age <- self$age + 1;
  self
};

let annees_suivantes <- fn(self: Personne, annees: int): Personne {
  self$age <- self$age + annees;
  self
};

embed State<Personne>::*;

let jean <- Personne:{ nom: "Jean", age: 25 }.state();
jean.annee_prochaine();                 // mutates jean in place
jean.annees_suivantes(annees = 5);      // mutates jean in place

let snapshot <- jean.get();              // ordinary State API still works
```

The lifted call is equivalent to:

```typr
jean.update(\p -> p.annee_prochaine());
jean.update(\p -> p.annees_suivantes(annees = 5));
```

Because the operation mutates the shared state, a lifted `T -> T` method returns `Empty` (the same return contract as `update`/`set`), not a new `Personne` and not a new `State`.

Selective import makes the exposed surface explicit:

```typr
embed State<Personne>::{annee_prochaine}; // only this method is lifted
```

A `State<Personne>` with no `embed State<Personne>::...` directive keeps today's behavior: calling `annee_prochaine` directly on it is a type error, and `get`/`update` remain the way to operate.

## Reference-level explanation

### Directive

```
embed State<ConcreteType>::*;
embed State<ConcreteType>::{name1, name2, ...};
```

- `embed` is already a keyword in record field position; this form is a top-level/module-scope directive (parser disambiguates by position: directive `embed State<...>::...` vs record field `embed field: Type`).
- The target is a concrete `State<T>` application, not a generic `State<T>` binder and not an arbitrary type constructor. (A generic lifting rule would reintroduce global inference/lifting costs.)
- The directive is scoped to the module/file where it appears (exact scoping/resolution rules to be specified with the module system).

### Eligible methods

For `embed State<T>::*`, a function is eligible when:

1. Its first parameter is `self: T` (the inner type, not `State<T>`).
2. Its return type is `T` (a functional update of the inner value).
3. It is not variadic in a way the desugaring cannot forward (same restriction to make explicit as record embed's variadic limit).
4. It is visible in scope at the directive site (or per module-resolution rules).

For each eligible method `m : (self: T, a1: A1, ..., an: An) -> T`, the compiler makes available a lifted method:

```typr
fn m(self: State<T>, a1: A1, ..., an: An): Empty
```

with body equivalent to:

```typr
self.update(\inner -> m(inner, a1, ..., an));
```

(Argument forwarding preserves named/positional calling conventions.)

### Non-eligible methods

- Methods returning a non-`T` value (getters/projections like `fn name(self: Personne): char`) are **not** lifted by `*`. They are accessed via `state.get().name()`. Lifting them would require a read-lift category with different semantics; this can be a future extension but is out of scope here.
- Methods whose first parameter is not `self: T` are not lifted.
- `State`'s own methods (`get`, `set`, `update`, `version`, `map`, `derive`, `state`) are never shadowed or replaced.

### Collisions

Collisions are errors (no silent shadowing), consistent with record embed:

- Lifting a name that conflicts with a native `State` method is an error.
- Two directives / sources that lift the same name onto the same `State<T>` are an error.
- A user-defined method already defined on `State<T>` with the same name is an error.

### Selective form

`embed State<T>::{m1, m2}` lifts only the listed names. Each listed name must resolve to an eligible method; otherwise it is a compile error (unknown name / ineligible signature).

### Typing

- The lifted call type-checks against the lifted signature `(State<T>, A1, ..., An) -> Empty`.
- No implicit lifting occurs without a directive. `State<T>` without a directive behaves exactly as today.
- This does not change `State<T>` invariance/value typing; it only adds callable method sugar/desugaring.

### Code generation / runtime

Today `State` values carry a single R class `"State"` (an environment) and do not encode `T` at runtime; `update.State` applies `f(value)` and mutates the environment. Two implementation strategies:

1. **Static desugaring only (preferred if feasible).** Resolve lifted calls at compile time to `update` + inner method call; emit the same R shape as hand-written `state$update(\(p) annee_prochaine(p, ...))` / `update.State` usage. No new R class needed; dispatch stays on `"State"`.
2. **Specialized runtime class/tag.** Give `State<Personne>` an additional class/tag (e.g. `c("State<Personne>", "State")`) and generate S3 methods `annee_prochaine.State_Personne <- function(self, ...) update(self, function(p) annee_prochaine(p, ...))`. Needed if method resolution must be available dynamically in R.

The implementation must pick one and document it; strategy (1) keeps runtime representation unchanged and avoids multiplying S3 classes.

## Gradual typing

The directive is fully opt-in and carries no effect on unannotated code. Without it, existing `State<T>` programs keep their current meaning. A lifted method is only available where the directive is in scope and where the inner method's `self: T` (and return `T`) are known; weakly-typed/unknown cases should not be implicitly lifted.

## Verdict changes

No existing accepted verdict should change. New witnesses (pending until implemented) should cover:

- `embed State<Personne>::*` lifts a `(Personne) -> Personne` method; calling it on `State<Personne>` type-checks and returns `Empty`.
- Lifted call with extra args forwards args (`annees_suivantes(annees = 5)`).
- Without the directive, calling the method on `State<Personne>` is rejected (today's `T042` behavior preserved).
- Ordinary `State` API (`get/set/update/version/map/derive`) still works alongside lifted methods.
- Selective `embed State<Personne>::{annee_prochaine}` lifts only the named method.
- Lifting a non-eligible method (returns non-`T`) is rejected.
- Collision with a native `State` method is rejected.
- Collision/duplicate lift is rejected.

## Drawbacks

- Adds a second meaning of `embed` (record-field composition vs. State lifting directive), which is syntactically distinguishable but conceptually denser.
- Introduces method-surface generation tied to `State` semantics; implementers must keep it aligned with `update` behavior.
- Concrete-only `State<ConcreteType>` keeps it explicit but means no generic one-liner for all `State<T>`.
- Read-only getter lifting is intentionally deferred, so users still write `state.get().fieldOrGetter()` for projections.

## Rationale and alternatives

- **Why not extend record `embed` to `State`?** Record embed assumes immutable structural rebuild of a record. `State` is a mutable reference cell; rebuilding would be wrong.
- **Why not implicit/global lifting for all `State<T>`?** That would add hidden method resolution for every `State` value and compounds existing inference/lifting complexity (vector lifting, dispatch/interface inference, weakly-typed closures). Opt-in keeps the cost local.
- **Why `Empty` return?** It matches `update`/`set` and makes mutation visible. Returning `State<T>` would suggest a new cell; returning `T` would expose a snapshot with unclear semantics.
- **Why only `T -> T`?** It has one obvious meaning (`update`). Other shapes (getters, `T -> U`, fallible updates) need distinct semantics and can be added later as explicit categories.
- **Alternatives considered:** method syntax sugar on `update` (`jean->annee_prochaine()`), a pipe/update macro, or a wrapper record `list { embed inner: Personne; s: State<Personne> }` (works today for immutable forwarding but not for mutating the shared state).

## Prior art

- Rust: no automatic lifting over `RefCell`/`Mutex`; users call `borrow_mut()`/`lock()` explicitly. Newtype/trait impls are explicit.
- Kotlin/Scala extension methods: explicit, scoped extensions; closest in "opt-in surface" spirit.
- Record embedding/composition in TypR itself: explicit `embed` field, no silent shadowing, monomorphic.
- Reactive/state wrappers in other ecosystems (signals/stores) typically expose explicit `update/set` rather than implicit domain-method lifting.

## Unresolved questions

- Should selective import support aliasing/renaming (`embed State<Personne>::{annee_prochaine as vieillir}`)?
- Should a read-lift category be added later for pure getters (`self: T -> U`) desugared to `self.get().m(...)`?
- What is the exact module scoping/export behavior of the directive?
- Should `*` include only methods declared in the same module/package, or any visible eligible method?
- Which codegen strategy is preferred: pure static desugaring (no runtime class change) vs specialized S3 class per `State<T>`?
- How does this interact with generic/monomorphized methods on `T` once those exist?
- Should the directive also accept a type alias that resolves to `State<ConcreteType>`?

## Future possibilities

- Selective read-lift / projection category (`T -> U` desugared via `get`).
- Batch lifting declarations for several state types.
- Module-level re-export of an embedded-state surface.
- Integration with a future method/trait system, if TypR grows one, while keeping explicit opt-in.

## Implementation notes (2026-12-26)

Choices made to implement the draft; each one can still be changed.

- **Codegen:** strategy 1, static desugaring. `m(s, a)` becomes `update(s, fn(x: T): T { m(x, a) })`. No new R class or method.
- **`*`:** every eligible function visible at the directive, wherever it was declared. Functions declared after the directive are not lifted.
- **Return type:** a method needs an explicit `T` return annotation to be eligible.
- **Scope:** the directive is local to its module and is not exported.
- **Not done:** aliasing (`as`), read-lift, type alias as directive target.
- **First-class use:** a lifted method exists only in call position (`jean.m()`, `m(jean)`), not as a value (`apply(jean, m)`).
- **Diagnostics:** `T073` (directive cannot be applied), `T074` (name collision).
