- **Status:** accepted
- **RFC PR:** n/a (validated in session)
- **Tracking issue:**
- **Implemented in:**
- **Start date:** 2026-12-31

# Operator interfaces, and closure types inferred from them

## Summary

Each basic operator belongs to exactly one interface of the standard library: `+` to `Add`, `-` to
`Sub`, and so on. The type checker uses that one-to-one link to infer the type of an unannotated
closure parameter: `{ a + b }` gets the type `(Add@A, Add@A) -> Add@A` instead of `(T0, T1) -> any`.

## Motivation

RFC 0050 adds closures whose parameters have no annotation. Today nothing is learned from the body:

```typr
let add <- { a + b };
add(1, "x");               # accepted by `typr check`, then fails in R
let total: int <- add(1, 2);   # rejected: Received any
```

The same gap rejects a closure returned where a function type is declared:

```typr
let make_adder <- fn(step: int): (int) -> int { { a + step } };
# Expected: fn(a: int) -> int
# Found:    fn(a: T0) -> any
```

The pieces already exist. An interface can declare an operator, and RFC 0034 bounds keep the
caller's type. This program compiles today:

```typr
type Addable <- interface { `+`: (Self, Self) -> Self };
let twice <- fn(item: Addable@A): Addable@A { item + item };
let res: int <- twice(3);
```

What is missing is a standard interface per operator, and inference that uses it.

## Guide-level explanation

"An operator works on any type that implements its interface. `int` and `num` implement the
arithmetic ones; your own type joins by defining the operator."

```typr
let add <- { a + b };
add(1, 2);        # int
add(1.5, 2.5);    # num
add(1, "x");      # error

type Money <- list { cents: int };
let `+` <- fn(left: Money, right: Money): Money { Money:{ cents = left$cents + right$cents } };
add(Money:{ cents = 1 }, Money:{ cents = 2 });   # Money
```

## Reference-level explanation

### Interfaces

```typr
type Add <- interface { `+`: (Self, Self) -> Self };
type Sub <- interface { `-`: (Self, Self) -> Self };
type Mul <- interface { `*`: (Self, Self) -> Self };
type Div <- interface { `/`: (Self, Self) -> Self };
type Rem <- interface { `%%`: (Self, Self) -> Self };
```

`int` and `num` satisfy them through the signatures already in `configs/std/std_R.ty`. No instance
is added for `char` or `bool`, and `int` is still not a subtype of `num`.

An operator is reserved to its interface: no other standard interface may declare it. Users keep
adding implementations for their own types, as they do today.

`==` maps to the existing `Eq`, and `<`, `>`, `<=`, `>=` to the existing `Ord`. `&&` and `||` take
`bool` only and need no interface.

### Inference

For each parameter without annotation:

1. Give it a fresh type variable.
2. When it is an operand of an operator, add the bound of that operator's interface and unify both
   operands. The result has the type the interface declares.
3. If unification reaches a concrete type, that type replaces the variable: `{ a * 2 }` is
   `(int) -> int`, and `{ a + step }` with `step: int` is `(int) -> int`.
4. Otherwise the variable is generalized under its bound: `{ a + b }` is `(Add@A, Add@A) -> Add@A`.
5. A parameter that no operator constrains keeps today's behaviour: `{ a }` is `(T) -> T`.

When several operators constrain one variable, its bound is the intersection of their interfaces:
`{ a * a + b }` is `(Add & Mul@A, Add & Mul@A) -> Add & Mul@A`. The interfaces are always listed in
the order of the table above, whatever the order in the body. The same type can be written by hand;
the id applies to the whole intersection, so `Add & Mul@A` and `Add@A & Mul@A` mean the same:

```typr
let square <- fn(left: Add & Mul@A, right: Add & Mul@A): Add & Mul@A { left * left + right };
```

A comparison adds no bound. It unifies its operands only when one of them already has an arithmetic
bound. `&&` and `||` give the type `bool`.

This applies to implicit closures and to the unannotated parameters of `\(...)`. When an expected
function type is known, its parameter types are used first.

Function subtyping (decision 0033), `Generic` equality (0030) and the four `Kind` categories (0036)
do not change.

### Emitted R

Operators and closures are emitted as today, and the five interfaces add no class to values. They get
one only when a program uses the interface in a signature of its own, as any interface does (methods
are dispatched on it). A closure whose type is now fully known, such as `(int) -> int`, is registered
in `types.R` like any other function of that type.

A function whose first parameter is a function dispatches on that parameter, and a closure has no class
of its own. The call therefore gives it one, whether the closure is written there or held by a variable:

```r
on_dog((function(a) { ball(a) }) |> as.Function2())
```

### Error messages

```text
No signature of function 'add' matches this call.
  Called with 2 argument(s): (1, "x")
  help: (Add@A, Add@A) -> Add@A
```

## Verdict changes

No existing witness changes. New witnesses:

```typr
#@witness RFC-0051
#@expect compiles
let add <- { a + b };
let total: int <- add(1, 2);
```

```typr
#@witness RFC-0051
#@expect rejects
let add <- { a + b };
let total <- add(1, "x");
```

```typr
#@witness RFC-0051
#@expect compiles
let make_adder <- fn(step: int): (int) -> int { { a + step } };
```

## Gradual typing

Unannotated `fn` parameters stay `Any`. Only closure parameters are inferred.

## Drawbacks

- `{ a * 2 }` only accepts `int`, so `double(1.5)` becomes an error: the literal `2` is an `int` and
  TypR has no numeric promotion.
- Calls that pass `check` today through `any` will be rejected.
- Mixed operands are unified, so `{ a * money }` needs an annotation (`\(x: int) x * money`) when `*`
  is defined on `(int, Money)`.
- Five more names (`Add`, `Sub`, ...) in the standard library may clash with user types.

## Rationale and alternatives

- **One `Numeric` interface for all operators.** Shorter types, but a type that only supports `+`,
  like `Money`, could not be used with `{ a + b }`.
- **Specialize the closure at each call, without interfaces.** Catches `add(1, "x")`, but gives the
  closure no type of its own to display or to check against `(int) -> int`.
- **Do nothing.** RFC 0050 closures would stay unchecked, which defeats their purpose.

## Prior art

Rust has one trait per operator (`Add`, `Sub`), and Haskell infers `Num a => a -> a -> a` from the
body. R groups operators in the S3 group generic `Ops`.

## Unresolved questions

1. **Comparisons.** `==` and `<` have their own typing rules and accept types that provide no `eq` or
   `compare`; only `int` implements `Eq`/`Ord` (RFC 0049). Requiring the interfaces now would reject
   `num` comparisons, so instances for the other primitives must come first.
2. **Vectors.** `+` has a `Vec` signature, so vectors satisfy `Add` and `add([1, 2], [3, 4])` works.
   The other operators have none, so `{ a * b }` rejects vectors.

Settled: several operators on one parameter combine their interfaces (`Add & Mul`) rather than build
an anonymous interface. The type stays readable in error messages and can be written by hand.

## Future possibilities

- Mixed operands, such as `Vec * int`, through an interface with a second type.
- Inference for unannotated `fn` parameters.

## Implementation checklist

- [x] `cases/0293-operator-interfaces-infer-closures/`,
      `cases/0294-operator-interfaces-reject-operands/` and
      `cases/0295-closure-argument-takes-the-expected-types/`
- [ ] `syntaxe.md` updated in `typr.github.io`
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
