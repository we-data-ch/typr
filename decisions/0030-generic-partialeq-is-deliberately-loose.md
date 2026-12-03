+++
title = "Generic `PartialEq` is deliberately loose"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "generics"]
docs = ["crates/typr-core/src/components/type/mod.rs", "crates/typr-core/src/processes/type_checking/unification.rs"]
+++

## Context

Several inference paths (notably return inference for untyped lambdas) still rely on this loose equality.

## Decision

`PartialEq` considers all `Generic` equal, all `IndexGen` equal, all `LabelGen` equal, and two `KindedGen` equal if their kind is equal. Real identity goes through `same_generic_key` (name) or `exact_equality`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`==` is **not** a generic identity test. Subtyping caches unless a rigid is mentioned. See also `bugs.md` **B-05** for the tension with `Hash`.
