+++
title = "Run R directly with R_LIBS rather than through uvr run"
status = "proposed"
date = "2026-10-19"
tags = ["toolchain"]
docs = ["crates/typr-cli/src/toolchain/env.rs"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0004 accepted`, or reject it if it misstates the choice.

## Context

The step 0 tests with uvr 0.4.7 showed that `uvr run -e` does not exist: `uvr run` only accepts a script file, and `uvr run /dev/stdin` prints nothing.

## Decision

`typr` launches `R` and `Rscript` itself, with `R_LIBS=<root>/.uvr/library` in the subprocess environment. uvr is a dependency for installing packages, not for executing R.

## Alternatives considered

- **Temporary script under `uvr run script.R`.** It works, but `typr` wanted no temporary script for each R invocation.

## Consequences

- Executing R does not need uvr at all.
- Worth reopening if uvr gains an equivalent of `-e`.
