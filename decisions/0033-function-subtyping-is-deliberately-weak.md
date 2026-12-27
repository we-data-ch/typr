+++
title = "Function subtyping is deliberately weak"
status = "superseded"
date = "2026-11-05"
tags = ["type-system", "subtyping"]
docs = ["crates/typr-core/src/components/type/mod.rs"]
superseded_by = "0051"
+++

## Context

Compare types structurally without letting parameter names into equality, and stay conservative.

## Decision

The function arm of `is_subtype_raw` compares arity, then each parameter and the return type with `strict_subtype`. `strict_subtype` accepts only `Empty`, `Any`, equality, a bare `<: Generic`, and recursion on `Function`; everything else ⇒ `false`. Parameter **names** are ignored.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

A wider record, a union, a refinement or a satisfied interface in a parameter or return makes function subtyping fail, even though `is_subtype_raw` would accept it at the top level. Parameters are compared **covariantly** (`p1 <: p2`), not contravariantly. See `bugs.md` **B-02** and **B-03**: the two are linked, and a policy must be decided before strengthening either one.

## Revisions

- 2026-12-26: Superseded by 0051: Function subtyping is contravariant in parameters and covariant in the return
