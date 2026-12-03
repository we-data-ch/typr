+++
title = "`types vendor` archives; it does not feed the build"
status = "accepted"
date = "2026-11-05"
tags = ["types", "external-definitions"]
docs = ["crates/typr-cli/src/type_registry.rs"]
+++

## Context

A single resolution path: the vendor is a backup or archive copy, not a parallel source.

## Decision

`typr types vendor` copies the definitions **already in the global cache** to `ty/vendor/<pkg>/` (manifest included). `check`/`build` keep reading `typr.lock` + the global cache, not `ty/vendor/`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`vendor` alone does not make a build independent of the cache in `0.6.2`; it fails if the cache is missing or the digest no longer matches.
