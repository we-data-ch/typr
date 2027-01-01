+++
title = "An external definition never breaks a build (D2)"
status = "accepted"
date = "2026-11-05"
tags = ["types", "external-definitions"]
docs = ["crates/typr-cli/src/type_registry.rs", "crates/typr-cli/src/type_definition.rs", "rfcs/0031-external-type-definitions.md"]
+++

## Context

An external definition is an untrusted entry: it can only **reduce** checking, never break correct code.

## Decision

A tier below the threshold, a missing lock, a missing cache, a different digest, an unreadable manifest or an R version outside `since`/`until` **never** makes `check`/`build`/`run` fail. The names concerned are loaded as `UnknownFunction` (variadic, `Any` return) with a warning.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

A build can succeed while being "less verified". `typr types update <pkg>` repairs the pin.
