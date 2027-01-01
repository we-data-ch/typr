+++
title = "#! gen annotations are metadata, never types"
status = "accepted"
date = "2026-11-26"
tags = ["type-system"]
docs = ["crates/typr-core/src/processes/schema/mod.rs"]
+++

## Context

Generation laws (`#! gen qte: poisson(lambda = 3)`) must accompany a type without changing its meaning: decision 0031 rules out any free-form predicate.

## Decision

The `#!` lines that precede a type declaration are metadata. They never influence typing and produce no code. `typr schema` copies them verbatim into `meta`, as a list keyed by first word, which allows several lines for the same field. A check (T4) can only emit warnings.

## Alternatives considered

- Integrate them into the type system: contrary to decision 0031.
- A field-to-law table in `meta`: it loses a field's second line (law and `na` proportion) and cannot express a relation between columns.

## Consequences

A consumer must parse the annotation text itself. A wrong annotation never breaks a build.
