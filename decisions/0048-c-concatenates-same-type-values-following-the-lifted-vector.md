+++
title = "c concatenates same-type values, following the lifted vector model"
status = "proposed"
date = "2026-12-04"
tags = ["type-system", "vectors"]
docs = ["crates/typr-core/src/processes/type_checking", "cases/0174-c-with-variable-argument-fails-typecheck/expect.md", "rfcs/0000-any-dynamic-operations.md"]
proposed_by = "human:Fabrice"
+++

## Context

Case 0174: `c(x, "b")` with `x: Any` and `@c: (...Any) -> Any` fails to type-check, because `c` is handled as an array constructor that demands homogeneous literals. In R, `c` is the everyday way to concatenate values, and code ported from R relies on it with variables, not only literals.

## Decision

`c` is a concatenator, not only a constructor. It accepts values of the same type, literals or variables, and returns their concatenation. It applies to vectors through lifting: this is TypR's vector model, where a scalar is a length-1 vector and operations on a vector are the lifted scalar operation. So `c(1, 2)`, `c(x, y)` with `x, y: int`, and `c(v, w)` with two `[int]` all type-check, and the result is the vector of the common element type. `c` over values of different types is still rejected. An `Any` argument is not an obstacle (see the RFC `any-dynamic-operations`). Compatibility with classic R is kept for same-type values only.

## Alternatives considered

1. **Keep `c` as a literal-only array constructor.** Simple, but breaks ported R code and makes `c` unusable with variables.
2. **Accept anything, as R does (coercion to the common type).** R's implicit coercion (`c(1, "b")` gives character) is exactly what TypR avoids.

## Consequences

Ported R code that concatenates same-type values compiles unchanged. The checker needs one rule for `c` on vectors, via lifting, instead of a literal special case. Reopen if mixed-type concatenation turns out to be needed (it would then need an explicit conversion). Implementation is not done: case 0174 stays OPEN until it lands.
