+++
title = "Write dependencies to both DESCRIPTION and uvr.toml, and warn on drift"
status = "proposed"
date = "2026-10-19"
tags = ["toolchain", "packages"]
docs = ["crates/typr-cli/src/r_manifest.rs"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0003 accepted`, or reject it if it misstates the choice.

## Context

`uvr add` neither reads nor modifies `DESCRIPTION`, yet an R package must declare its `Imports` there, so neither file can be derived from the other by uvr.

## Decision

`typr use <pkg>` writes to both `DESCRIPTION` and `uvr.toml`. `typr check` reports any difference between the two as a warning, since either file can be edited by hand.

## Alternatives considered

Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- Two files must stay aligned, and drift is reported rather than prevented.
- Checked on 2026-11-04: `r_manifest.rs` implements the comparison, and its header says drifts are warnings.
