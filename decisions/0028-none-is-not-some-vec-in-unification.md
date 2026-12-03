+++
title = "`None` is not `Some(vec![])` in unification"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "unification"]
docs = ["crates/typr-core/src/processes/type_checking/unification.rs"]
+++

## Context

Callers must be able to distinguish "this does not work" from "this works trivially". Both cases used to return an empty vec.

## Decision

In `unification_helper`, `None` = the two types are **not unifiable** (normal failure, e.g. `int` vs `char`); `Some(vec![])` = unifiable **without a new binding** (concrete types already equal, `Any`, `T` with `T`). `try_unify` preserves the distinction; `unify` collapses it to an empty vec.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

Choose the right entry point depending on whether the failure should be propagated or not.
