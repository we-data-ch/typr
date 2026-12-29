+++
title = "Union, record, and interface interaction rules"
status = "proposed"
date = "2026-12-29"
tags = ["type-system", "union", "record", "interface"]
docs = ["croisements.md"]
proposed_by = "agent"
+++

## Context

Unions, records, interfaces, UFCS, and blanket/embedding-style method provision create overlapping behaviours. The rules below capture the intended cross-feature semantics from the `croisements.md` design notes (2026-12-29), so future type-system changes have an explicit baseline.

## Decision

- **Union × interfaces.** A union satisfies an interface when all members implement it, except when `Self` appears multiple times in input positions.
- **Union × dispatch.** The compiler generates the type test; it does not go through `UseMethod`.
- **Union × open records.** Union is set-like and can collapse/erase distinctions; use tags for sum types.
- **Intersection × records.** Rejected when a field becomes empty (for example `{a: int} & {a: char}`).
- **UFCS × records.** `.` calls a function; `$` reads a field (transpiled as `x[["champ", exact = TRUE]]`).
- **Type conservation × open records.** Conserved only when the returned value derives from the argument.
- **Blanket × blanket.** The transversal overlap rule applies: reject overlaps unless one case is strictly more specific.
- **Embedding × blanket.** Only concrete methods are promoted; embedding comes last and any collision is reported.

## Alternatives considered

- Let a union satisfy an interface when any member implements it: rejected because callers could observe missing methods at runtime.
- Dispatch unions through S3 `UseMethod`: rejected because TypR unions do not map cleanly to S3 classes and the compiler needs static control.
- Merge conflicting record intersections by picking one field type: rejected because it would silently make a field unusable or unsound.
- Allow `$` to fall back to method/UFCS lookup: rejected because field access and method dispatch must stay syntactically distinct.

## Consequences

The checker needs structural rules for union/interface satisfaction, including the `Self`-in-input-position exception. Record intersection must compute field intersections and fail on empty fields.

Open records require care around type conservation: operations that build a fresh record cannot claim to preserve the original open-record identity. Tagged records remain the safe representation for sum types when open-record unions would collapse.
