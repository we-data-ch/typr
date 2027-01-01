+++
title = "Derive the compiled standard library from a documentation catalogue"
status = "proposed"
date = "2026-09-11"
tags = ["stdlib", "soundness"]
docs = ["crates/typr-mcp/data/stdlib.md", "tools/classify_tiers.R"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0013 accepted`, or reject it if it misstates the choice.

## Context

Users and the MCP server want typed signatures for common R functions, and a wrong signature is worse than none because it causes confusing type errors or wrong R casts.

## Decision

One curated catalogue feeds two artefacts: rich documentation for the MCP server, at every confidence level, and the typed overlay embedded in the compiler, limited to the high-confidence subset. The compiled standard library is a by-product of the catalogue, not the other way round.

## Alternatives considered

Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- **Implementation not verified.** The source is a plan. `tools/classify_tiers.R` and the T1 mention in the generated `stdlib.md` point that way, but check how far it went before accepting this.
