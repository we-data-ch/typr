+++
title = "Gate filesystem access on the wasm32 target, not on a feature"
status = "proposed"
date = "2026-07-03"
tags = ["wasm", "build"]
docs = ["crates/typr-core/Cargo.toml"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0010 accepted`, or reject it if it misstates the choice.

## Context

Filesystem operations in `typr-core` used to be disabled by a `wasm` feature. Cargo's feature unification enabled it across the workspace because `typr-wasm` requested it, which silently turned module-file writes into no-ops in native `cargo build --workspace` binaries.

## Decision

Filesystem operations are disabled through `target_arch = "wasm32"`. The `wasm` feature remains for compatibility but gates nothing.

## Alternatives considered

Not recorded in the sources. Add them when reviewing, if you remember them.

## Consequences

- A build's filesystem behaviour no longer depends on which crates are in the build.
- The empty `wasm` feature remains as a leftover that could be removed along with its request in `typr-wasm`.
