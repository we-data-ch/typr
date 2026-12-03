+++
title = "One shared grading, one stateless MCP server"
status = "accepted"
date = "2026-11-05"
tags = ["mcp", "tutor"]
docs = ["crates/typr-mcp/src/tutor.rs", "crates/typr-cli/src/tutor.rs", "crates/typr-mcp/data/tutor"]
+++

## Context

A single definition of "passed", and a stateless tool server.

## Decision

Grading is a single function, `typr_mcp::tutor::grade`, used by both the terminal and MCP: comment stripping, `forbids` rules, the real compiler in memory, `Expect::Compiles` or `Expect::TypeError`, `requires` rules, `passed = feedback.is_empty()`. Only the CLI persists `.tutor-progress.json` (`passed`, `hints`) in its `typr-tutor/` workspace; the MCP server persists **nothing**.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`typr tutor solution N` remains the only use of the solutions.
