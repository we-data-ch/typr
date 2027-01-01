+++
title = "S3 is generated, not hand-written"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "transpiler"]
docs = ["crates/typr-core/src/processes/transpiling/mod.rs", "crates/typr-core/src/components/language/var.rs", "crates/typr-core/src/components/context/mod.rs", "crates/typr-core/src/components/context/vartype.rs", "crates/typr-core/src/components/context/graph.rs", "crates/typr-cli/src/project.rs"]
+++

## Context

No manual dispatch to maintain; the deterministic order avoids reshuffling between builds; the `.default` fallback guarantees that `UseMethod` always finds something.

## Decision

A top-level typed function is emitted as a `name.Class` method (generic name first). `generic_functions.R` writes the stub `name <- function(x, ...) UseMethod('name', x)`. `Type::Any`, a bare generic, a pure interface and `Foreign<T>` fall back to `.default`, so a `name.default` method is emitted. `generic_functions.R` is sorted by name.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`Var::display_type` adds the `.Class` suffix only if the name is a known **method binding**. `name<Type>(...)` forces `name.Type` and **bypasses** `UseMethod`, after checking that a method exists.

## Revisions

- 2027-01-01: Reopened with the maintainer's agreement, after a study of the generated R. The class suffix is derived from the first parameter's static type, which is structural, while UseMethod is nominal: calls the checker accepts find no method (cases 0307-0313), and distinct overloads share one R name (cases 0300-0303). Direction to specify in an RFC: resolve a call statically when the receiver type is known, and keep UseMethod for open dispatch. Until that RFC is accepted and implemented, the decision above describes the current behaviour.
