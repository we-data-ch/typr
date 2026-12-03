+++
title = "`document` does not resolve external definitions"
status = "superseded"
date = "2026-11-05"
tags = ["documentation", "types"]
docs = ["crates/typr-cli/src/project.rs"]
superseded_by = "0042"
+++

## Context

Session finding: `document_impl` builds `Context::default().set_environment(Environment::Project)` directly and **never** calls `load_project_type_definitions`: neither `typr.lock` nor the type cache. The likely history: `document` was written before external definitions were generalized.

## Decision

A finding, not a deliberate decision: `document` does not resolve external definitions. The type-check in `document` only sees the stdlib; external names fall back to `UnknownFunction`.

## Alternatives considered

Align `document` with `check` by loading `typr.lock` and the type cache. That is the likely path, but it was not settled in the notes.

## Consequences

`.Rd` files may show `Any` or imprecise types, and `document` may accept a program that `check` would reject. This is probably not intended: see `bugs.md` **B-08**.

## Revisions

- 2026-12-02: Superseded by 0042: document resolves external definitions like check and build
