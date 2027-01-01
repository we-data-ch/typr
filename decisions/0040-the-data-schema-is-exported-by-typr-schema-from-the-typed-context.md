+++
title = "The data schema is exported by typr schema from the typed context"
status = "accepted"
date = "2026-11-26"
tags = ["cli", "type-system"]
docs = ["crates/typr-core/src/processes/schema/mod.rs"]
+++

## Context

Tools outside the compiler (`tr.nu`, `pont.R`, `tr gen`) need the complete description of the data. The IR erases refinements and literal unions by design (`ir/lower.rs`), and no output kept the full schema (`plan-typr.md`, T3).

## Decision

The `typr schema [--json] [FILE]` command and the MCP `schema` tool export the type aliases declared in the program, resolved in the typed context, before any erasure. The IR is not modified. The format is versioned (`SCHEMA_VERSION`); an interval is written as in `refinement.rs`, one measure and two open or closed bounds. Fields, variants and literals keep declaration order. A type error stops the export.

## Alternatives considered

- Extend `typr spg`: a directed package graph, bigger, and not its role.
- An option of `typr ir`: that command is a debugging aid with a non-stable format.

## Consequences

The format is a contract with external tools: an incompatible change bumps the version. Types with no data shape (functions, interfaces) are exported as `opaque`.
