+++
title = "Serve the MCP tools in-process, without filesystem access"
status = "proposed"
date = "2026-09-10"
tags = ["mcp", "ai"]
docs = ["crates/typr-mcp/src/lib.rs"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0009 accepted`, or reject it if it misstates the choice.

## Context

AI agents need the compiler's verdicts and the language reference without being pointed at a project on disk. The WASM build for the playground had already shown that checking works without I/O.

## Decision

`typr mcp` runs over stdio, as a subcommand and never an `npx` or `sh -c` one-liner. `check` and `build` work in-process, with no filesystem, project directory or `.typr_cache`. Documentation resources are vendored snapshots compiled in with `include_str!`, not live fetches.

## Alternatives considered

- **Fetching the docs live.** Not chosen; the crate documentation states the snapshot approach but not the reason.

## Consequences

- Snapshots in `crates/typr-mcp/data/` must be refreshed by hand, and no CI check ties them to the docs site yet.
- This is why the decision log is not exposed through this crate: it is a user-facing server with no filesystem access.
