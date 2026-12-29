+++
title = "Overload resolution rejects overlaps unless one case is strictly more specific"
status = "proposed"
date = "2026-12-29"
tags = ["type-system", "overload", "dispatch"]
docs = ["croisements.md"]
proposed_by = "agent"
+++

## Context

Overloading interacts with lifting, open-world/package dispatch, partial application, unions, and `any`. Without a single rule, overlapping overloads create ambiguous calls and R/S3 dispatch cannot represent some distinctions. This records the cross-feature dispatch choices extracted from the `croisements.md` design notes (2026-12-29) so future changes can take them into account.

## Decision

Overload declaration follows one transversal rule: any overlap is rejected unless one case is strictly more specific than the other.

Cross-feature rules:

- **Overload × lifting.** `f(num)` and `f([n, num])` overlap, so the transversal rule applies. Dispatch is resolved before monomorphisation.
- **Overload × open world.** Between TypR packages, apply a Rust-like orphan rule. External S3 methods are treated as `any`, with a warning.
- **Overload × partial application.** If the first parameter is open, infer its type from context (for example `map`); otherwise require a turbofish.
- **Overload × union.** Calling on `int | char` when there are two separate overloads is rejected; the compiler suggests an overload on the union.
- **Overload × union of records.** Rejected when records overlap without tags (for example `{a: int} | {b: char}`).
- **Overload × `any`.** Turbofish is mandatory, with a runtime type test in the generated R.

## Alternatives considered

- Allow overlapping overloads and pick an arbitrary winner: rejected because it makes dispatch order-dependent and hides ambiguity.
- Resolve scalar/vector overloads by R S3 class at runtime: not sufficient when two TypR types collapse to the same R class.
- Accept calls on unions by trying each member overload implicitly: rejected because it hides missing union overloads and makes dispatch less predictable.

## Consequences

The compiler must have a clear specificity ordering for overloads, and it must reject ambiguous pairs early (at declaration/call resolution, not at R runtime).

Open points carried by the source note:

1. **Overload × lifting is not fully settled.** If a scalar is `[1, num]`, then `num` may be strictly more specific than `[n, num]` and the transversal rule would accept the pair; but in R both have the same class and S3 cannot distinguish them. The implementation must either reject that pair explicitly or resolve the call statically.
2. **Missing dimensions.** Strict broadcasting ("1 or n") was chosen earlier, but length 0 and the exact status of `[1, int]` remain unresolved.
3. **`mut` is still missing**, especially around open records and type conservation.
4. **`5 / 2` remains open** because `int` and `num` are disjoint.

Point 1 depends on the status of `[1, int]` and blocks part of point 2. This decision should be revisited or superseded once that choice is made.
