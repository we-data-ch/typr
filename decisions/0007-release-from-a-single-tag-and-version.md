+++
title = "Release from main with one tag and one version source"
status = "proposed"
date = "2026-09-06"
tags = ["release", "ci"]
docs = ["RELEASING.md", "CONTRIBUTING.md"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0007 accepted`, or reject it if it misstates the choice.

## Context

A release reaches crates.io, where a number cannot be reused, along with an editor extension, an R runner and a playground that must all agree.

## Decision

`main` holds what is publishable, and contributions land through PRs on `develop`. Pushing a `vX.Y.Z` tag triggers the whole distribution. `[workspace.package] version` in `Cargo.toml` is the only reference version, and `nu publish.nu sync` propagates it. CI refuses to publish if the versions disagree.

## Alternatives considered

Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- The confirmation in `nu publish.nu ship`, just before the merge, is the last reversible moment.
- `CONTRIBUTING.md` notes that the guard only fully holds if `main` is protected on GitHub.
