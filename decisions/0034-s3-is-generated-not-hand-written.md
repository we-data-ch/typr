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
