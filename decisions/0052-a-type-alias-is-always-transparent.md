+++
title = "A type alias is always transparent"
status = "accepted"
date = "2027-01-01"
tags = ["type-system", "transpiler"]
docs = ["rfcs/0033-erasure-at-the-native-boundary.md", "cases/0300-overloads-on-transparent-aliases-overwrite/expect.md", "rfcs/0000-bare-values-and-static-calls.md"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

`type Meters <- num;` and `type Seconds <- num;` are accepted today as two overload targets, yet both definitions are emitted under one R name and the last one wins silently (case 0300). RFC-0033 already calls an alias "a transparent name". A study of the generated R (2027-01-01) needed the rule to be explicit before choosing what a value carries at run time.

## Decision

`type A <- B;` gives `B` another name and never creates a new type. `A` and `B` are interchangeable everywhere: checking, overload resolution, dispatch and run-time representation. `opaque` is the way to declare a distinct type.

## Alternatives considered

- Aliases that behave as distinct types for dispatch only: the checker accepts a `num` where a `Meters` is expected, so the value cannot prove which alias it was declared with.

## Consequences

- Two overloads that differ only by aliases of the same type have the same signature and must be rejected (case 0300).
- Two aliases of the same type cannot implement the same interface differently; `opaque` is needed for that.
- A run-time class cannot be the identity of an alias. What a named record keeps as its class, and for what purpose, is left to the RFC that revises 0034 and 0044.

## User impact

Programs that overload a function on two aliases of the same type will be rejected. They already return wrong results today.

## Revisions

- 2027-01-01: Status proposed -> accepted: Stated by the maintainer in session: an alias is always transparent
- 2027-01-01: The maintainer confirmed that this includes named records: two records with the same fields are one type, and overloads on both are rejected. The class of a record is a label for R, not its identity.
