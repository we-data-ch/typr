+++
title = "Replace renv with uvr, without a transition release"
status = "accepted"
date = "2026-10-19"
tags = ["toolchain", "packages"]
docs = ["crates/typr-cli/src/toolchain/uvr.rs"]
+++

## Context

Project packages were managed with `renv`. A plan from 2026-10-19 recorded the move to uvr, a single Rust binary inspired by `uv`.

## Decision

`renv` is removed outright, with no transition release, because nobody uses it and there are no projects to migrate. Every package installation is explicit and goes through uvr: there is no implicit installation any more, including in the type checker.

## Alternatives considered

`uvr import --lock` is noted as available should anyone ever need to migrate. Other package managers: Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- Checked on 2026-11-04: `crates/typr-cli/src` has no remaining mention of `renv`, and `toolchain/uvr.rs` states that nothing calls `install.packages` silently.
- uvr becomes a required external tool for installing packages.

## Revisions

- 2026-11-04: Status proposed -> accepted.
