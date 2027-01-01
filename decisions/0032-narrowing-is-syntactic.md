+++
title = "Narrowing is syntactic"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "narrowing"]
docs = ["crates/typr-core/src/processes/type_checking/narrowing.rs"]
+++

## Context

Inexpensive, predictable, without a solver; the runtime (`coerce_to`) checks the rest.

## Decision

Narrowing starts only from conditions: the subject is a bare variable (`Value`) or `length(x)` (`Length`); `&&` in the true branch, `||` in the false branch, `!` inverts; facts about the same variable are meets; lengths are rounded to integers. One visible binding, base reducible to `Vec`/`Integer`/`Number`, an empty intersection ⇒ no narrowing.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`x != 5` narrows only in the `else`; `x == 5` narrows only in the `then`.
