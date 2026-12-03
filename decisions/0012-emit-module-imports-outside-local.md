+++
title = "Emit module imports outside the module's local() block"
status = "proposed"
date = "2026-06-15"
tags = ["transpiler", "modules"]
docs = ["crates/typr-core/src/processes/transpiling/mod.rs"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0012 accepted`, or reject it if it misstates the choice.

## Context

roxygen2 ignores a `#' @include` tag buried in a `local({...})`, so module dependencies were invisible to it. Option A hoisted those tags into the file header with `INCLUDE_STACK`, but `mod` was still treated as a body statement.

## Decision

The transpiler partitions a module's body into file-level imports and runtime body, and emits the imports before the `local({...})` block (option C1). The AST is unchanged.

## Alternatives considered

- **Option A alone.** Fixed the urgent roxygen2 problem but not the structural cause.
- **Option C2, separating imports in the AST.** Deferred until the separation is needed outside transpilation, such as in type checking or tooling.

## Consequences

- Checked on 2026-11-04: the `C1` partition and `INCLUDE_STACK` are both in `transpiling/mod.rs`.
- C2 remains open. This draft does not establish whether every acceptance criterion in the note was met.
