+++
title = "R functions used by a contract's tests are limited to std and TypR/ in the first version"
status = "proposed"
date = "2026-12-03"
tags = ["type-system", "testing"]
docs = ["rfcs/0037-project-ledger.md"]
proposed_by = "agent"
+++

## Context

RFC 0037 (unresolved question 4) lets a contract file carry `Test {}` blocks. In a contract file,
`@name: T;` means "the project defines `name`", not "R already provides `name`" as in `TypR/`.
A test may still need an R function the project neither defines nor takes from `std`
(`expect_equal` comes from testthat, but, say, `stats::sd` does not). The contract has no way to
say "this one is imported". The conformance check (T063 to T066) would report it as undefined.

## Decision

In the first version of the ledger, a contract file may only use names that `std` or `TypR/`
provide, plus the testthat expectations the test build already loads. A name that resolves to
neither is an error in the contract file, reported like any other unresolved name. No import
directive is added to contract files for now.

## Alternatives considered

- **A directive such as `@import stats::sd: (num) -> num;`.** Most expressive, and the contract
  would state the R surface it depends on. It adds syntax to the parser, to the generated
  grammars and to the conformance rules, before any real contract has needed it. Lost on cost
  and on timing, not on merit.
- **Allow any R function, unchecked.** The contract could then call anything, and the compiler
  could no longer tell a typo from an import. It defeats the purpose of a checked contract.
- **Move such tests out of `spec/` into `TypR/` tests.** Always possible, and it is the
  workaround under this decision. It keeps the contract free of R details.

## Consequences

Easier: no new syntax, the grammar manifest is untouched, and the contract stays small and
checkable. Harder: a contract test that needs an outside R function must live in `TypR/` tests
instead, which is not locked by `spec.lock`. Reopen this decision, and supersede it with the
directive option, once two real contracts have needed an imported function.
