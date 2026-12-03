+++
title = "Emit plain, readable R with no runtime"
status = "proposed"
date = "2026-09-08"
tags = ["principle", "transpiler"]
docs = ["README.md", "rfcs/README.md"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0014 accepted`, or reject it if it misstates the choice.

## Context

TypR is a typed superset of R, aimed at people who read and ship R. The date is when the README first states this; the principle may be older.

## Decision

Generated code is readable, stock R, with no runtime and no companion library. Any helper a feature needs must be shown, and R that already works keeps working.

## Alternatives considered

Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- `rfcs/README.md` makes this a criterion for accepting an RFC, so proposals must show the emitted R.
- It limits features that would be simpler with runtime support.
