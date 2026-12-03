+++
title = "The occurs check only covers `Generic`"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "unification"]
docs = ["crates/typr-core/src/processes/type_checking/unification.rs"]
+++

## Context

Only `Generic` can, along current paths, produce a self-referential substitution (`T ↦ [T]`) that would make `type_substitution` loop.

## Decision

`type_contains_generic` walks the whole structure but only recognizes `Type::Generic`; `IndexGen`, `LabelGen` and `KindedGen` are not covered. The check is wired only into the `Generic` arm.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

A **latent** gap for the other variables; see `bugs.md` **B-06**.

## Revisions

- 2026-12-02: `KindedGen` is now covered by the occurs check (`type_contains_generic` via `same_generic_key`, a dedicated arm in `unification.rs:303`). `IndexGen` and `LabelGen` remain uncovered, but they only unify with concrete types (`Integer`/`Char`): the risk of a self-referential substitution is nil as things stand. The decision holds for `IndexGen`/`LabelGen`; see `lacunes.md` step 3.
