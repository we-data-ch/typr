+++
title = "`trust` is a floor, not a ceiling"
status = "accepted"
date = "2026-11-05"
tags = ["types", "external-definitions"]
docs = ["crates/typr-cli/src/standard_library.rs", "rfcs/0031-external-type-definitions.md"]
+++

## Context

The project must be able to declare the **minimum** confidence it accepts without shutting out safer definitions.

## Decision

An entry is loaded if `rank(entry.tier) >= rank(trust)`, with `T1 = 3 > T2 = 2 > T3 = 1`. The default is `T2`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`trust = "T2"` accepts `T1` and `T2` but degrades `T3`. The RFC sentence "`T3` = trust generated code too" describes `trust = "T3"`, not the default.
