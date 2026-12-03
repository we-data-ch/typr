+++
title = "`typr.lock` pins type knowledge, not R dependencies"
status = "accepted"
date = "2026-11-05"
tags = ["types", "external-definitions"]
docs = ["crates/typr-cli/src/type_registry.rs", "crates/typr-cli/src/type_definition.rs", "rfcs/0031-external-type-definitions.md"]
+++

## Context

R dependencies are already declared in `DESCRIPTION`; the lock serves the **reproducibility of type knowledge**.

## Decision

The lock records, per package: `package`, `repository`, `version`, `rev`, `digest` (sha256 of the contents), `tier` and `r_version_seen`. It is committed; the cache `~/.cache/typr/types/<pkg>/<digest>/` is not. On load, the digest is **recomputed** and compared.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

A missing cache or a different digest ⇒ the definition is ignored (D2), never a build error.
