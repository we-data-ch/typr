+++
title = "Generated validators check a field's full type"
status = "accepted"
date = "2026-11-26"
tags = ["type-system", "transpiler"]
docs = ["crates/typr-core/src/processes/transpiling/validators.rs"]
+++

## Context

`validate_<Type>` only checked a field's base class: a field of type `int & (> 0)`, `"a" | "b"` or an array was checked only for presence, and a nested record required the R class, which rejected data coming from JSON (`plan-typr.md`, T2).

## Decision

Generated validators always check, with no mode or option, the full type of each field and column: base class, literal unions, refinements, array elements and nested records. A nested record is checked structurally and inline, without requiring its class. `num` accepts integers. A type with no runtime shape (generic, function, tagged union) is checked only for presence.

## Alternatives considered

- Restrict these checks to `--checked` or to an option per type: an `int & (> 0)` that accepts `-2` is misleading.
- Call `validate_Adresse` for a nested field: an alias imported from another module does not have its validator in R scope.

## Consequences

An `as.Type()` that used to pass may now fail. Generated code grows, the more so because nested records are expanded inline. Aliases that are neither records nor data frames gained no checks.
