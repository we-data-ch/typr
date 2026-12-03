+++
title = "MCP over stdio, in-memory execution"
status = "accepted"
date = "2026-11-05"
tags = ["mcp", "ai", "wasm"]
docs = ["crates/typr-mcp/src/lib.rs", "crates/typr-cli/src/cli.rs"]
+++

## Context

Reuse the playground configuration (`typr-wasm`): everything in memory, no filesystem, no project directory, no cache or module expansion on disk. This is also what makes the server robust for long-running AI use: a parser panic is caught by `catch_unwind` and converted into an `S000` diagnostic.

## Decision

`typr mcp` is an **stdio** MCP server (rmcp, `transport-io`), with no HTTP/SSE. `check`/`build` run with `Environment::Wasm`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`build` returns R even with type errors, but not after a syntax error. JSONL logging in `$XDG_DATA_HOME/typr/mcp-logs`, 50 sessions retained, can be disabled with `TYPR_MCP_LOG=off`.
