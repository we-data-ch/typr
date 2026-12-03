+++
title = "The crates.io publication order is topological"
status = "accepted"
date = "2026-11-05"
tags = ["release", "ci", "crates-io"]
docs = [".github/workflows/release.yml", "publish.nu"]
+++

## Context

Each internal dependency is declared with a `path` **and** a version number; at `cargo publish`, cargo requires the dependency to already exist on the registry at a compatible version.

## Decision

Six crates: `typr-core` → `typr-lsp` → `typr-mcp` → `typr-graph` → `typr-cli` → `typr` (the `CRATES` constant in `publish.nu` and the loop in the `crates-io` job). `typr-wasm` is **not** published on crates.io.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

The job skips crates that are already published (a `curl` check against the crates.io API), which makes a replay idempotent.
