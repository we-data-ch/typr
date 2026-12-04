+++
title = "Any is a dynamic escape hatch: field access, call and iteration return Any"
status = "proposed"
date = "2026-12-04"
tags = ["type-system", "gradual"]
docs = ["rfcs/0000-any-dynamic-operations.md", "cases/0173-for-loop-over-any-rejected/expect.md"]
proposed_by = "human:Fabrice"
+++

## Context

Cases 0173, 0177, 0179 (found porting `typrtools`): `for`, `$` and a call are rejected on an `Any` value, which leaves no usable operation on untyped R data. RFC-0028 already makes calls to untyped R functions unchecked and `Any`-typed; this extends the same idea to every `Any` value.

## Decision

Field access (`e$k`), a call (`f(x)`) and iteration (`for (n in x)`) on an `Any` value are accepted without checking, and each returns `Any`. Typed values keep their current errors. Details and open questions are in `rfcs/0000-any-dynamic-operations.md`; this decision stays `proposed` until that RFC is accepted.

## Alternatives considered

1. **Keep rejecting**: `Any` becomes a dead end.
2. **Return a type variable**: hides that the result is unchecked.
3. **Require an explicit cast**: heavier, can be layered on later.

## Consequences

Ported R code and generated registries become usable. Errors on `Any` move to run time, and `Any` propagates. Implementation not started: cases 0173, 0177, 0179 stay OPEN.
