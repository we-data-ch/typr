+++
title = "Function subtyping is contravariant in parameters and covariant in the return"
status = "accepted"
date = "2026-12-26"
tags = ["type-system", "subtyping"]
docs = ["crates/typr-core/src/components/type/mod.rs", "crates/typr-core/src/processes/type_checking/function_application.rs", "crates/typr-core/src/processes/type_checking/mod.rs", "crates/typr-core/src/components/type/function_type.rs"]
supersedes = ["0033"]
proposed_by = "human:Fabrice"
validated_by = "human:Fabrice"
+++

## Context

This replaces decision 0033: Function subtyping is deliberately weak. 0033 asked for a policy before strengthening the relation (bugs B-02 and B-03). `is_subtype_raw` already followed the policy below, but calls did not. A function passed as an argument went through `get_gen_type`, which ignored mismatched parameters, returns and arity, or through `verify_named_generics`, which compared parameters covariantly. `zork(1, gi)` was accepted with `f: (int) -> int` and `gi: (int) -> num`, while the valid `ap(dog, fa)` with `f: (T) -> U` lost its result type.

## Decision

`(C) -> D` is a subtype of `(A) -> B` when `A <: C` and `D <: B`. Both functions have the same number of parameters, and the rule applies to each parameter. Every type is a subtype of itself. Parameter names are ignored.

The full subtyping relation is used inside function types, so record width, unions, refinements and interfaces count. The same rule holds for annotations, returns, fields and function arguments of a call.

At a call, a parameter or return that still mentions a generic is compared once the generic is known from the other arguments. An argument function whose return type is `Any` is accepted for any expected return, because `Any` is what a lambda body yields before it is specialized.

## Alternatives considered

- Keep 0033: it no longer described the code and left calls unsound.
- Covariant parameters: a function that needs a `Dog` could then receive any `Animal`.
- Bind a generic to every alias argument in `get_gen_type`: this would also change calls that take no function, such as `pair(animal, dog)`, so it is left out of this decision.

## Consequences

Some calls that used to type-check are now refused, because their callback could receive a value it does not accept or return a value the callee does not expect. Callbacks with wider parameters or narrower returns are accepted, including with generics.

`crates/typr-core/tests/subtyping_soundness.rs` and `cases/0212-callback-variance-at-call` lock the behaviour.

## User impact

The error is reported on the call. Widen the callback's parameter type, or narrow its return type, to fix it.
