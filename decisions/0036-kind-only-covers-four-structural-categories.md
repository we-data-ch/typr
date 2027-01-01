+++
title = "`Kind` only covers four structural categories"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "generics"]
docs = ["crates/typr-core/src/components/type/kind.rs", "crates/typr-core/src/processes/type_checking/unification.rs"]
+++

## Context

Numeric generics go through `IndexGen` (index and length arithmetic) and `type_arithmetic::accepts_number_kind`; `KindedGen` is only for **structural** categories.

## Decision

`%` = record, `@` = interface, `^` = string, `?` = boolean. `Number` and `Integer` deliberately have no `Kind`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`type_kind` returns `None` for `Number` (and any non-reducible type), which is **permissive**; but the `KindedGen` arm of unification **explicitly** rejects `Number` and `Integer` before that permissive `None`. `@` is also used as a bound separator (`Lovable@A`).
