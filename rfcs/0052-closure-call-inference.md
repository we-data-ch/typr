- **Status:** accepted
- **RFC PR:** n/a (validated in session)
- **Tracking issue:**
- **Implemented in:**
- **Start date:** 2026-12-31

# Closure types inferred from the functions they call

## Summary

A closure that passes its parameter to a function learns from that function. When the function has one
implementation, `{ ball(a) }` takes its parameter and return types. When it has several, the closure
keeps an open parameter and its body is checked at each call, with the type of the argument: the result
is the one of the implementation R will run, and an argument no implementation accepts is rejected. A
closure that reads a field of its parameter, such as `{ a$age }`, is checked the same way.

## Motivation

RFC 0051 infers closure parameters from operators only. A function call in the body teaches nothing, and
the closure is `(T0) -> any` (measured on `develop`, 2026-12-31):

```typr
type Cat <- list { name: char };
type Dog <- list { age: int };
let ball <- fn(x: Cat): char { x$name };
let ball <- fn(x: Dog): int { x$age };

let play <- { ball(a) };
play(true);                       # accepted, then fails in R: no method for 'logical'
let name: char <- play(cat);      # rejected: Received any
map([true, false], { ball(a) });  # accepted, then fails in R
```

`ball(true)` is rejected, so wrapping a call in a closure loses the check. A single implementation does
not help: with `let shout <- fn(s: char): char { s };`, `{ shout(a) }` is `(T0) -> any` too, and
`map([1, 2], { shout(a) })` is accepted. Neither
does a field: `{ a$age }` is `(T0) -> any`, and calling it with `3` is accepted.

## Guide-level explanation

"A closure accepts what its body accepts."

```typr
let shout <- fn(s: char): char { s };
let echo <- { shout(a) };         # (char) -> char
echo("ABC");                      # char
echo(3);                          # error

let play <- { ball(a) };
play(cat);                        # char
play(dog);                        # int
play(true);                       # error: no implementation of 'ball' accepts bool

let years <- { a$age };
years(dog);                       # int
years(cat);                       # error: Cat has no field 'age'
```

To fix one type, annotate the parameter: `\(pet: Dog) ball(pet)` is `(Dog) -> int`. A `@pub` closure
of this kind must be annotated, so that its type can be read where it is exported.

## Reference-level explanation

No syntax changes. The rules extend the inference of `0051-operator-interfaces.md` and apply to the same
parameters: those of implicit closures and the unannotated ones of `\(...)`. An expected function type
still comes first.

### One implementation

The candidates of a call are the signatures visible under that name that accept its number of arguments.
When there is exactly one:

1. A parameter used directly as an argument is unified with the type declared there, as with a known
   operand in RFC 0051.
2. The call has the declared return type, which the enclosing operators and calls can use. With
   `size: (char) -> int`, `{ size(a) + b }` is `(char, int) -> int`.
3. A declared `Any` teaches nothing. A declared type that is generic or an interface leaves the
   parameter open, and the closure follows the rule below.

If one parameter receives two different types, the closure is rejected where it is defined.

### Several implementations

The parameter stays open and the closure is *open*: the checker keeps its body and the context of its
definition.

1. **Call.** `play(cat)` types the body again with `a: Cat`. The call has the type of the body, and the
   errors of the body are reported at the call.
2. **Passed as an argument.** When the callee expects known parameter types, the body is typed with
   them, whether the closure is written there or held by a variable: `on_dog(play)` works like
   `on_dog({ ball(a) })`.
3. **Passed to a generic function.** Once `map` has settled its `T`, the body is typed with it. Its
   errors are reported, where today only operator errors are.
4. **Implementations** are looked up where the closure is defined.
5. An argument of type `Any` is accepted and the result is `any`.

A closure that leaves these paths, for instance stored in a list, is `(T0) -> any` as today.

### Fields

Reading a field of an open parameter (`a$age`) makes the closure open too, with the same rules. When
the parameter already has a type, from an operator, a call or an expected type, the field is checked
against it at the definition.

### Exports

An open closure cannot be `@pub`: the module would export a type that says nothing. Annotating its
parameters closes it. A closure whose type is settled, `(char) -> char` or `(Add@A, Add@A) -> Add@A`, is
exported as today.

### Display

A message that shows the type of an open closure lists one signature per implementation, when its only
open parts are one parameter and one overloaded call, and there are at most four implementations:

```text
(Cat) -> char
(Dog) -> int
```

Otherwise, and for a field, it shows `(T0) -> any`. The list is for reading only: calls are checked with
the body, so a type that `ball` accepts by subtyping is accepted too.

### What does not change

Overload resolution, function subtyping (decision 0033) and unification are used as they are. RFC 0051
keeps its results: `{ a + b }` is `(Add@A, Add@A) -> Add@A`.

### Emitted R

Unchanged. The closure stays `function(a) { ball(a) }` and `UseMethod` picks the method at run time.

### Error messages

```text
No signature of function 'ball' matches this call.
  Called with 1 argument(s): (true)
  In the closure 'play', called here with a = bool
  help: 'ball' exists but none of its signature(s) accepts these arguments:
            (Dog) -> int
            (Cat) -> char
```

```text
The closure 'play' cannot be exported: its parameter 'a' has no type.
  help: annotate it, for example `\(pet: Dog) ball(pet)`
```

## Verdict changes

No existing witness changes. New witnesses:

```typr
#@witness RFC-0052
#@expect compiles
let shout <- fn(s: char): char { s };
let echo <- { shout(a) };
let word: char <- echo("ABC");
```

```typr
#@witness RFC-0052
#@expect rejects
let shout <- fn(s: char): char { s };
let echo <- { shout(a) };
echo(3);
```

```typr
#@witness RFC-0052
#@expect compiles
type Cat <- list { name: char };
type Dog <- list { age: int };
let ball <- fn(x: Cat): char { x$name };
let ball <- fn(x: Dog): int { x$age };
let play <- { ball(a) };
let name: char <- play(Cat:{ name = "Tom" });
let age: int <- play(Dog:{ age = 3 });
```

```typr
#@witness RFC-0052
#@expect rejects
type Cat <- list { name: char };
type Dog <- list { age: int };
let ball <- fn(x: Cat): char { x$name };
let ball <- fn(x: Dog): int { x$age };
let play <- { ball(a) };
play(true);
```

```typr
#@witness RFC-0052
#@expect compiles
type Dog <- list { age: int };
let years <- { a$age };
let age: int <- years(Dog:{ age = 3 });
```

```typr
#@witness RFC-0052
#@expect rejects
let years <- { a$age };
years(3);
```

```typr
#@witness RFC-0052
#@expect rejects
module tools { @pub let years <- { a$age }; };
```

## Gradual typing

A body that calls only untyped R functions teaches nothing, and the closure stays `(T0) -> any`. The
unannotated parameters of `fn` stay `Any`.

## Drawbacks

- Programs that pass `check` today through `any` will be rejected.
- An open closure has no single type that says what it accepts. With more than four implementations, the
  reader has to look at `ball`.
- Exported closures that compile today may need an annotation.
- Its errors appear at the call, not at the definition, as with C++ templates.
- Adding a second implementation of `ball` turns `{ ball(a) }` from a closure with a fixed type into an
  open one, which can break code that relied on that type.
- The body is typed once per call.

## Rationale and alternatives

- **Infer an interface**, `interface { ball: (Self) -> R }`, as RFC 0051 does for operators. It gives
  the closure a readable type, but only when every implementation returns the same type: here `ball`
  returns `char` or `int`.
- **Give the closure one signature per implementation**, `(Cat) -> char` and `(Dog) -> int`. The type is
  readable and errors can list it. With several parameters or calls the signatures multiply.
- **Use a union**, `(Cat | Dog) -> char | int`. `play(dog)` would be `char | int`, less precise than
  `ball(dog)`.
- **Reject the closure and ask for an annotation.** Simple, but `map(pets, { ball(a) })` has all the
  information it needs.
- **Do nothing.** Wrapping a call in a closure keeps losing its check.

## Prior art

C++ generic lambdas (`[](auto a) { return ball(a); }`) are checked at each call. Haskell infers a class
constraint, which needs one shared result type. R resolves the method at run time.

## Unresolved questions

None. Settled with the maintainer on 2027-01-01: messages list the signatures of an open closure when
there are few, field accesses follow the same rule as calls, and an open closure must be annotated to be
exported.

## Future possibilities

- The same inference for the unannotated parameters of `fn`.

## Implementation checklist

- [x] `cases/0297-closure-types-inferred-from-calls/` and
      `cases/0298-closure-rejects-what-its-calls-do/`
- [ ] `syntaxe.md` updated in `typr.github.io`
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
