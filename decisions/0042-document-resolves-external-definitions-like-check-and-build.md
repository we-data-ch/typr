+++
title = "document resolves external definitions like check and build"
status = "accepted"
date = "2026-12-02"
tags = ["documentation", "types"]
docs = ["crates/typr-cli/src/project.rs"]
supersedes = ["0027"]
+++

## Context

This replaces decision 0027: `document` does not resolve external definitions.

Session finding (2026-11-04/05): `document_impl` did not load
`load_project_type_definitions`, so the type-check in `document` only saw the
stdlib and accepted programs that `check` rejected. Verified obsolete on
2026-12-02: `document_impl` now calls
`load_project_type_definitions(Path::new("."), …)`
(`crates/typr-cli/src/project.rs:2192`), aligned with `check`/`build`.

## Decision

`document` loads the pinned type definitions (`typr.lock` + type cache) via
`load_project_type_definitions`, exactly like `check` and `build`. The
type-check in `document` therefore sees the same external signatures as those
commands, and the `.Rd` files reflect the real types.

## Alternatives considered

- **Load nothing (0027)**: `.Rd` with `Any` or imprecise types and acceptance of
  programs that `check` rejects. Rejected: inconsistency between commands.
- **Load but degrade silently**: already the behaviour of
  `load_project_type_definitions` (D2, decision 0017); kept as is.

## Consequences

`document`'s `.Rd` files and SPG gain precision and consistency with `build`.
Cost: `document` now depends on the type cache and `typr.lock` (missing ⇒
degradation to `UnknownFunction`, never a failure, cf. 0017). Reopen if a
`document` deliberately isolated from external definitions is wanted.
