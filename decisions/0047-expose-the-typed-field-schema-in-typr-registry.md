+++
title = "Expose the typed field schema in .typr_registry"
status = "proposed"
date = "2026-12-03"
tags = ["transpiler", "registry", "cli"]
docs = ["crates/typr-cli/src/project.rs"]
proposed_by = "human:Fabrice"
+++

## Context

Consumers of generated R need the declared data shape that is already
exported by `typr schema`. The registry previously exposed only names,
constructors, validators and coercers, even though the typed context still
contained fields, aliases, refinements and literals.

## Decision

Build `.typr_registry` from the same `export_schema` result used by the JSON
schema. Record fields with their declared type and optionality, and expose
alias `base`, `enum` and `refine` data. Represent the project source set with
a stable SHA-256 hash in `generator$sources`.

## Alternatives considered

- Keep fields only in JSON: it would make `typrtools` depend on an extra file
  and parser.
- Duplicate field discovery in the CLI: it would drift from `typr schema`.
- Hash generated R: it would conflate compiler changes with source changes.

## Consequences

The registry becomes a plain-R, versioned view of the typed schema. Registry
generation grows with the schema, and source changes now change the registry
hash and can be reported by `typr build --check`.

## User impact

This implements `rfcs/0000-contract-follow-ups.md` for registry consumers.
