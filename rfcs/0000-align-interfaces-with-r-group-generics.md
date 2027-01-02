- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2027-01-02

# Aligning TypR interfaces with R group generics (Ops, Math, ...)

## Summary

TypR already maps basic operators to one interface each (`Add`, `Sub`, `Mul`, `Div`, `Rem`, plus `Eq` and `Ord`). R groups the same operators into S3 group generics (`Ops`, `Math`, `Summary`, `Complex`). The two views disagree: an `Ops` method in R is not an `Add`/`Sub`/... interface in TypR, and types that implement `Ops` are not automatically `Add`. This RFC proposes a one-to-one correspondence between TypR operator interfaces and R group-generic dispatch, so a type that is `Add` in TypR is emitted as an `Ops` method in R and vice versa.

## Motivation

Today the compiler generates `UseMethod` stubs per function name (`+`, `-`, ...), and R dispatches through `Ops`/`Math`/`Summary`/`Complex` group generics. A user who writes an R package method for `Ops` (e.g. `Ops.MyType`) gets no recognition from TypR, and TypR's `Add` interface does not guarantee that `+` dispatches through R's `Ops`. The emitted R and the type-level view can drift.

## Guide-level explanation

Each TypR operator interface corresponds to exactly one R group generic:

- `Add`/`Sub`/`Mul`/`Div`/`Rem`/`Eq`/`Ord` ↔ `Ops`
- `Math`-style functions (`abs`, `sqrt`, `log`, ...) ↔ `Math`
- `Summary`-style functions (`sum`, `mean`, `min`, `max`, ...) ↔ `Summary`
- complex-number functions ↔ `Complex`

A type that implements an interface gets the matching R group-generic method emitted automatically, and a hand-written R method registered for a group generic is reflected back as the interface.

## Reference-level explanation

To be specified.

## Gradual typing

Unchanged.

## Drawbacks

- Requires mapping the full set of R group-generic functions to TypR interfaces, including `Math` and `Summary` which have no TypR interface today.

## Rationale and alternatives

- Keep the two views separate: simpler, but leaves the drift unaddressed.

## Prior art

R's S3 group generics; Rust's operator traits.

## Unresolved questions

1. Should `Math`/`Summary`/`Complex` become TypR interfaces, or stay R-only?
2. How does a user declare a method for a group generic without a matching TypR interface?
