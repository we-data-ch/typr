- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** unreleased (after 0.7.1)
- **Start date:** 2026-12-29

# Parametrized interfaces and generic interface methods

## Summary

An interface can take type parameters, `type Iter<T> <- interface { ... }`, and its arguments are
checked: a type that yields `int` is an `Iter<int>` and not an `Iter<char>`. When the argument is a
generic, it is inferred from the type that satisfies the interface. An interface method can also have a
generic of its own, chosen at each call. The emitted R does not change.

## Motivation

The syntax is accepted today, and the number of arguments is checked, but the argument is ignored:

```typr
type Boxy<T> <- interface { get_it: (Self) -> T };
type Point <- list { x: int };
let get_it <- fn(a: Point): int { a$x };

let wrong <- fn(a: Boxy<char>): int { 1 };
wrong(Point:{ x = 1 });                       # accepted: Point gives an int, not a char

let read <- fn(a: Boxy<T>): T { a.get_it() };
let r: int <- read(Point:{ x = 1 });          # refused: "type int doesn't match type T"
```

The first call is a soundness hole. The second is the useful case, and it does not work.

A method with its own generic is accepted in an interface and cannot be called:

```typr
type Foldable <- interface { fold_with: (Self, U, (U, int) -> U) -> U };
let total <- fn(s: Foldable@A): int { s.fold_with(0, fn(acc: int, x: int): int { acc + x }) };
# No signature of function 'fold_with' matches this call.
```

Without these two features, the standard library cannot describe an iterator, a collection, a
statistical model with its input and output types, or a distribution over something else than `num`.

## Guide-level explanation

An interface says what a type can do. A type parameter names a type that depends on the
implementation:

```typr
type Predictor<X, Y> <- interface { predict_one: (Self, X) -> Y };

type Line <- list { slope: num, origin: num };
let predict_one <- fn(m: Line, x: num): num { m$slope * x + m$origin };
```

`Line` is a `Predictor<num, num>`. Nothing declares it: the signature of `predict_one` says so.

Give the arguments to ask for one kind of predictor, or generics to accept all of them:

```typr
let at_zero <- fn(m: Predictor<num, num>): num { m.predict_one(0.0) };
let apply_to <- fn(m: Predictor<X, Y>, x: X): Y { m.predict_one(x) };

let y: num <- apply_to(Line:{ slope = 2.0, origin = 1.0 }, 3.0);
```

A generic that is not listed after the interface name belongs to the method. The caller of the method
chooses it, as for an ordinary function:

```typr
type Foldable<T> <- interface { fold_with: (Self, U, (U, T) -> U) -> U };
```

Here `T` is fixed by the collection, and `U` by each call.

For someone who knows R: an interface is a list of S3 generics that a class must have methods for. The
parameters add what S3 cannot say, which is the type those methods take and return.

## Reference-level explanation

### Syntax

No new form and no new lexeme. `type Name<T, U> <- interface { ... }`, `Name<int, char>` and
`Name<int>@A` are already parsed.

### Two kinds of generics

In `type I<P...> <- interface { m: S, ... }`, a generic of a signature `S` is:

- an **interface parameter** if it is in `P`;
- a **method generic** otherwise. It is quantified over this method only.

`Self` is neither. Two declarations are refused:

- a parameter that no method mentions: it could never be checked nor inferred;
- a method generic that appears only in the return type, for the reason that already gives T017.

### Satisfaction

A type `C` satisfies `I<A...>` when, for each method `m: S` of `I`, `C` has a function `m` whose signature
is compatible with `S`, with `Self` replaced by `C` and each parameter by its argument. Compatible has
its current meaning: parameters are contravariant and the return type covariant (decision 0051).

Method generics are opaque during this comparison. An implementation must work for every `U`: one that
only handles `U = int` does not satisfy `Foldable<T>`. One that is more general does.

### Inference

When a parameter `a: I<X>` receives a `C`, and `X` is a generic of the function, `X` is bound by
matching the signature of `I`'s methods with those of `C`.

This always has at most one answer. Overloads are told apart by their first parameter only (T077), so
`C` has a single function `m`, and `C` determines `X`. TypR needs no coherence rule and no associated
types for this.

If two methods, or another argument of the call, give `X` incompatible types, the call is refused.

### Bounds and subtyping

- `I<int>` without a suffix means `I<int>@I`, as in RFC 0034, but the shared variable is per interface
  **and arguments**. `fn(a: I<int>, b: I<char>)` has two variables.
- With an explicit id, one id has one bound: `fn(a: I<int>@A, b: I<char>@A)` is T047.
- Inside a body, `a: I<X>@A` has the methods of `I` with `X` substituted. A method generic gets a fresh
  variable at each call.
- `I<A>` is a subtype of `I<B>` when the methods of `I<A>` satisfy those of `I<B>`. Variance follows from
  the signatures and is never declared.
- `I<int>(x)`, the compile-time validator, checks the arguments too.

### Interaction with what already exists

- **Unions.** A union satisfies `I<A>` when every member does, except for a method that takes `Self`
  twice. This is today's rule.
- **Lifting.** It never satisfies an interface.
- **Intersections.** `Iter<int> & Sized` works as for plain interfaces.
- **Generic types.** `Box<T>` can satisfy `Boxy<T>` through `fn(b: Box<T>): T`. The method is
  instantiated for the actual box before it is compared. This fails today for plain interfaces too.
- **Rust target.** Interfaces are monomorphised there (RFC 0032). Parameters are substituted earlier, so
  the backend sees none.

### Emitted R

Unchanged. Type parameters are erased, and dispatch still uses the class of the first argument. For the
`get_it` above:

```r
`get_it.Point` <- (function(a) {
  {
    a[["x", exact = TRUE]]
  } |>
    as.Integer()
}) |>
  as.Generic()
```

### Error messages

Wrong argument, with two notes instead of the general T042 text:

```
Type error: `Point` is not a `Boxy<char>`.
  `get_it` returns int, but `Boxy<char>` requires char.
  help: `Point` satisfies `Boxy<int>`.
```

Unused parameter:

```
Type error: Parameter `U` of interface `Boxy` is not used by any method.
  help: Remove it, or use it in the signature of a method.
```

Implementation less general than the method:

```
Type error: `fold_with` for `Bag` only accepts U = int, but `Foldable<int>` requires it for every `U`.
```

The first and third are new texts for a failed call; the second needs a new code.

## Verdict changes

No existing witness concerns interfaces, so no verdict changes. Some programs that compile today will be
refused: those that pass a type to an interface whose arguments it does not match. New witnesses:

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
type Boxy<T> <- interface { get_it: (Self) -> T };
type Point <- list { x: int };
let get_it <- fn(a: Point): int { a$x };
let read <- fn(a: Boxy<T>): T { a.get_it() };
let r: int <- read(Point:{ x = 1 });
```

```typr
#@witness RFC-0000
#@expect rejects T042
#@pending RFC-0000
type Boxy<T> <- interface { get_it: (Self) -> T };
type Point <- list { x: int };
let get_it <- fn(a: Point): int { a$x };
let wrong <- fn(a: Boxy<char>): int { 1 };
wrong(Point:{ x = 1 });
```

## Gradual typing

Nothing changes for code without interfaces. `I<Any>` accepts every type that has the methods with the
right number of parameters. An implementation that returns `Any` satisfies any argument in return
position, and gives `X = Any` when `X` is inferred.

## Drawbacks

- Signatures become harder to read. An R user has no equivalent for `Predictor<X, Y>`.
- The scope of a generic depends on whether it is listed after the interface name. Forgetting `<T>`
  silently turns a parameter into a method generic, and the error comes later, at the implementation.
- Inference adds a matching step to each call that has an interface parameter with a generic argument.
- Programs that pass a wrong argument today stop compiling. They are wrong, but they run.

## Rationale and alternatives

- **Associated types**, as in Rust (`type Item`). They express that `Self` determines `T`. TypR gets this
  from T077, so they would add a concept and no power.
- **Parameters without method generics.** Smaller, but `Foldable` stays impossible, and it is the main
  reason to have `Iter<T>` next to `map` and `fold`.
- **Refusing `interface` with parameters.** The honest minimum if this RFC is declined: the syntax must
  not be accepted and ignored.
- **`Self<A>`**, which `Functor` and `Monad` need. It requires parameters over type constructors, in
  unification and in the syntax. Not proposed: `map` and `Option` already cover the common uses.

## Prior art

- **R.** S3 and S4 dispatch on classes and say nothing about returned types. S7 checks the types of
  properties, and does not relate the types of a method.
- **Rust.** Trait parameters are inputs, associated types are outputs. The distinction exists because a
  type can implement `Add<int>` and `Add<num>`; here it cannot.
- **Haskell.** Classes with several parameters need functional dependencies to be inferred well. `Self`
  determining the others is such a dependency, always on.
- **Go.** Structural interfaces with type parameters, and at first no generic methods. That gap is what
  users of its collections met first.
- **TypeScript.** Structural generic interfaces, with variance deduced from the members, as here.

## Resolved questions

Settled by the maintainer on 2026-12-29, when the RFC was accepted.

1. **Method generics are implicit.** Every generic that is not a parameter belongs to its method.
2. **`I<Any>` needs no turbofish.** Reopen this if decision 0054 is accepted.

Still open: whether `Iter<[2, int]>` keeps the length when inferred was not tested.

## Implementation notes

- The constructor `I<A>(x)` checks its argument for one parameter only: `I<A, B>(x)` does not parse.
- A module exports its signatures reduced, so two parameters of the same interface are not tied through `use`,
  and a refused call gets the general message.

## Future possibilities

- `Iter<T>`, `Foldable<T>`, `Indexed<T>`, `Predictor<X, Y>`, `Transformer<X, Y>` and `Distribution<T>` in the
  standard library or in dedicated modules.
- `for` over any type that satisfies `Iter<T>`.

## Implementation checklist

Blocking bugs, to fix first: cases 0234 (a bound does not satisfy itself), 0235 (generic arrays at run
time) and 0241 (`Self` inside another type).

- [x] `cases/0243-parametrized-interface-argument-checked/` and
      `cases/0244-interface-method-with-own-generic/`, both `fixed`
- [x] Substitution of the arguments, and opaque method generics:
      `type_checking/interface_satisfaction.rs`, and the interface arm of `is_subtype_raw`
- [x] Inference at the call: `type_checking/function_application.rs`
- [x] Shared variable per interface and arguments: `type_checking/signature_normalization.rs`
- [x] Refused declarations and error messages
- [x] A case for `Box<T>` satisfying an interface
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [x] `Implemented in:` filled in above
