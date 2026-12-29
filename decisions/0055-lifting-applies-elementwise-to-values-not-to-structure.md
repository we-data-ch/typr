+++
title = "Lifting applies elementwise to values, not to structure"
status = "proposed"
date = "2026-12-29"
tags = ["type-system", "lifting", "vectors"]
docs = ["croisements.md"]
proposed_by = "agent"
+++

## Context

TypR lifts scalar operations over vectors, but lifting interacts with unions, `NA`, interfaces, records, data frames, `any`, partial application, and UFCS. The cross-feature rules need to be explicit so the type checker and codegen do not invent ad hoc "magic" propagation. This records the lifting choices extracted from the `croisements.md` design notes (2026-12-29).

## Decision

Lifting is an elementwise operation over values. It does not implicitly walk into structured types or bypass typing rules.

Cross-feature rules:

- **Lifting × union.** A vector of `int | NA` is `[n, int | NA]`, not a union of vectors.
- **Lifting × NA.** Applying a function defined on `int` to `[n, int | NA]` is rejected; there is no magic NA case. Propagation goes through ordinary functions.
- **Lifting × interfaces.** Lifting never counts as satisfying an interface.
- **Lifting × records.** Lifting does not enter record fields; it applies only to a vector of records.
- **Lifting × DataFrame.** No row-by-row lifting by default.
- **Lifting × `any`.** Never implicit: require a turbofish and emit a runtime test.
- **Lifting × partial application.** Lifting happens only once all arguments are provided.
- **Lifting × UFCS.** Same priority as normal resolution: concrete first, then lifting.

## Alternatives considered

- Implicitly propagate `NA` through any lifted scalar function: rejected because it makes `NA` a special case instead of an ordinary typed value.
- Lift through record fields / DataFrame rows automatically: rejected because it blurs value-level lifting with structural traversal.
- Let lifted values satisfy interface requirements implicitly: rejected because it would make interface satisfaction depend on container shape rather than the value's type.

## Consequences

Type checking must distinguish "a vector whose elements are a union" from "a union of vector types" and must reject NA-containing element types unless the called function accepts them.

The interaction with overloads remains sensitive to the status of `[1, int]` and length-0 vectors (see decision 0054). Broadcasting is intended to be strict ("1 or n"), but the exact dimension model is not fully settled.
