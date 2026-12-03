+++
title = "`@extern` and `@importFrom` have no generic stub"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "transpiler"]
docs = ["crates/typr-core/src/components/context/mod.rs"]
+++

## Context

These names refer to an R function that **already exists** (sometimes `pkg::fn`). The stub would **shadow** it at the call site: the call would hit the stub and dispatch instead of calling the real function — this is the shape of the "nlevels bug".

## Decision

`@extern` / `@importFrom` names are excluded from `get_all_generic_functions`, so `generic_functions.R` does not write a `UseMethod` stub for them.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

Calls are transpiled directly to their R name.
