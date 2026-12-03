+++
title = "A refinement is an interval over a measure"
status = "accepted"
date = "2026-11-05"
tags = ["type-system", "refinement"]
docs = ["crates/typr-core/src/components/type/refinement.rs", "crates/typr-core/src/processes/type_checking/refinement_check.rs"]
+++

## Context

This representation gives canonical `Hash`/`Eq` and a simple algebra for free, without a solver.

## Decision

No free-form predicate: `Measure` is either `Value` (the scalar) or `Length` (`length(x)`), and `RefinementSet` keeps at most **one interval per measure**, sorted. `&` is the meet of intervals, a contradiction yields the empty interval, and implication is inclusion.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`!=` cannot be represented in the true branch (a union of two intervals), but the false branch turns it into `==` by negation.
