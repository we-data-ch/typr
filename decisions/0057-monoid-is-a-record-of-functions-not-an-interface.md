+++
title = "Monoid is a record of functions, not an interface"
status = "accepted"
date = "2026-12-29"
tags = ["type-system", "interface", "stdlib"]
docs = ["crates/typr-cli/configs/std/ord.ty", "rfcs/0000-parametrized-interfaces.md"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

A monoid is an associative operation with a neutral element. The neutral element is a value that depends on the type alone, so an interface would need a method without `Self` in its parameters, which S3 dispatch cannot select (decision 0034).

There is a second problem that a witness does not solve: one type has several monoids. `int` has one for the sum and one for the product. A structural interface gives a type a single implementation per method name.

## Decision

`Monoid<T>` is a record that holds the neutral element and the operation. It is passed explicitly, as the first argument:

```typr
type Monoid<T> <- list { empty: T, combine: (T, T) -> T };

let mconcat <- fn(m: Monoid<T>, v: [#N, T]): T { v.fold(m$empty, m$combine) };

let int_sum: Monoid<int> <- :{ empty = 0, combine = fn(a: int, b: int): int { a + b } };
let int_prod: Monoid<int> <- :{ empty = 1, combine = fn(a: int, b: int): int { a * b } };
```

`Semigroup` stays an interface, `{ combine: (Self, Self) -> Self }`, because its only method takes `Self`.

The laws are documented and are the author's responsibility: `combine` is associative, and `empty` is neutral on both sides.

## Alternatives considered

- **An interface with `empty: () -> Self`.** No type can satisfy it.
- **An interface with a witness**, as for `Default` (decision 0056). It allows one monoid per type, and folding an empty array has no witness to offer.
- **A wrapper type per monoid**, such as `Sum` and `Product` in Haskell. It fits interfaces, but every element must be wrapped and unwrapped.
- **No `Monoid`**, only `fold(init, f)`. It covers the simple uses. The record adds a name for a pair of values that must agree, which `OnlineStatistic` and parallel folds need.

## Consequences

Folding an empty array works, and a type can have as many monoids as needed. The caller names the monoid, which is explicit but longer.

Two limits of compiler 0.7.1:

- The binding must be annotated. `Monoid:{ empty = 0, combine = ... }` is refused, because `T` is not inferred from the fields.
- `m` comes first. A generic array as first parameter fails at run time (case 0235).

This was checked with the example above. `Monoid` is not in the standard library yet. Reopen this decision if interfaces gain methods selected without a value.

## Revisions

- 2026-12-29: Status proposed -> accepted.
