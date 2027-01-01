+++
title = "A validator rejects NA unless the type contains na"
status = "accepted"
date = "2026-11-26"
tags = ["type-system", "transpiler"]
docs = ["crates/typr-core/src/processes/transpiling/validators.rs"]
+++

## Context

Fields of type `int`, `num`, `char` and `bool` accepted `NA`, even though `typr_refine_value` rejects it (`isTRUE(all(NA))` is `FALSE`).

## Decision

A validator rejects `NA` in a field, column or array, unless the type contains `na` (`num | na`). With `na`, the other checks apply only to present values, and a field that is entirely `NA` passes regardless of its R class.

## Alternatives considered

- Accept `NA` everywhere: real data would pass without the type saying so.

## Consequences

Data with gaps must declare `| na`. Code that built a record with `NA` now fails at runtime.
