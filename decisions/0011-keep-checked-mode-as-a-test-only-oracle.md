+++
title = "Keep --checked as a test-only oracle, never a production mode"
status = "proposed"
date = "2026-07-18"
tags = ["soundness", "testing"]
docs = ["crates/typr-core/src/processes/transpiling/checked_assertions.rs"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0011 accepted`, or reject it if it misstates the choice.

## Context

A gap between a static type and the runtime class shows up late, as a `no applicable method` several calls away from its cause.

## Decision

`typr build --checked` and `typr run --checked` emit an R assertion at each typed boundary, derived mechanically from the static type. The mode exists to test the compiler and is never meant for production.

## Alternatives considered

Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- Every existing `lab/` test and `r-run` case becomes a semantic oracle when rerun under `--checked`.
- Default output stays free of assertions, which fits the decision that generated R carries no runtime.
