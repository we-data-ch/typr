+++
title = "`verify` compares the three version channels"
status = "accepted"
date = "2026-11-05"
tags = ["release", "ci"]
docs = [".github/workflows/release.yml", "publish.nu"]
+++

## Context

All distribution channels must carry the same version; `nu publish.nu sync` propagates the version from `Cargo.toml` to the other two.

## Decision

The `verify` job requires `tag == Cargo.toml` **and** equality with `editors/vscode/package.json` and `editors/rstudio/DESCRIPTION`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

A mismatch makes `verify` fail with `::error::`; since all other jobs depend on it through `needs`, **no** distribution goes out. The binary/Wasm/Docker versions are not compared: they are **derived** from the tag.
