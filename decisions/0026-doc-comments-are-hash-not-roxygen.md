+++
title = "Doc comments are `#`, not `#'`"
status = "accepted"
date = "2026-11-05"
tags = ["documentation", "parser"]
docs = ["crates/typr-core/src/processes/parsing/mod.rs", "crates/typr-core/src/processes/spg/doc_attach.rs", "crates/typr-cli/src/rd_renderer.rs"]
+++

## Context

TypR does not use the roxygen convention: documentation is extracted from its own comment AST (`Lang::Comment`), then attached by `doc_attach`.

## Decision

A doc comment is a block of ordinary `#` comments immediately before a declaration. The parser strips only the **first** `#`, so `#' Text` produces `' Text` (a literal apostrophe).

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`parse_doc` recognizes only four things: the **first line** = title; `@param <name> <text>` on **one line**; `@return <text>` on one line; `@examples`, which captures **verbatim through the end** (put it last). Everything else becomes the description, joined with spaces: `@title`, `@description`, `@details`, `@seealso` therefore appear **literally**. `@pub`, `@export`, `@testable` are declaration annotations, not doc tags.
