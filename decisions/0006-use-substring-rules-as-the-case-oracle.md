+++
title = "Use substring rules, not expected R files, as the case oracle"
status = "proposed"
date = "2026-06-15"
tags = ["testing"]
docs = ["cases/README.md", "crates/typr-cli/src/cases.rs"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0006 accepted`, or reject it if it misstates the choice.

## Context

Each bug in the `cases/` catalogue needs an automatic verdict, and the generated R changes shape for reasons unrelated to any given bug.

## Decision

A case's `expect.toml` lists only what must or must not appear in the generated R, or in the captured output of a real run. A complete expected R file is never written. `golden/` is captured by `typr case freeze` as an optional safety net, never written by hand.

## Alternatives considered

- **A complete expected R file.** Ruled out by the catalogue's README, which values rules for being robust to formatting and self-documenting.

## Consequences

- Rules can read like a transcription of the anomaly noted in prose.
- `@run` output is never golden-diffed, because it contains timings that vary between runs.
