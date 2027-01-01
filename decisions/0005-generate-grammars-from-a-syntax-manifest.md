+++
title = "Generate editor grammars from a single syntax manifest"
status = "proposed"
date = "2026-09-09"
tags = ["syntax", "tooling"]
docs = ["crates/typr-core/src/components/syntax/mod.rs", "CONTRIBUTING.md"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0005 accepted`, or reject it if it misstates the choice.

## Context

The same syntax had been written down by hand six times: the parser, the VS Code grammar, the playground's Monarch rules, the docs site's Prism rules, the Vim syntax and the LSP's semantic tokens. The copies had drifted: editors coloured Rust keywords TypR never had, and real TypR keywords nowhere.

## Decision

`crates/typr-core/src/components/syntax/mod.rs` is the single source of truth, a plain data description of the lexemes. Grammars are generated from it with `typr syntax`, and tests enforce the invariant in both directions against the parser.

## Alternatives considered

- **Making one grammar format the source.** Rejected because TextMate and tree-sitter do not convert into one another, so the source has to sit one level above any format.

## Consequences

- Committed grammars must never be edited by hand.
- Adding a keyword also reaches the docs site, whose build fails if a lexeme has no gloss.
