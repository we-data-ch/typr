# TypR 0.7.0 — what changed since 0.6.2

## TypR values at native R boundaries (RFC 0033)

Two values of the same TypR type could carry different R classes depending on
how they were built (constructor, validator, bare literal), so R functions that
inspect representation — `identical`, `all.equal`, `testthat::expect_equal`,
`unique`, `match`, `%in%` — disagreed with the type checker.

TypR now keeps its S3 classes for its own method dispatch, and erases them
where a value crosses into a native R call:

- TypR-owned classes are removed before the R function sees the value;
- results whose type is known statically are tagged again with that type;
- R-owned classes such as `factor` and `data.frame` are preserved;
- a TypR function passed as a callback to an R function (`lapply`, …) is
  wrapped so it still receives typed values.

The rule sits on the call to the R function, not on a list of "dangerous"
functions, so a user function that wraps `identical` is covered too. The type
checker is unchanged; the emitted R gains `erase()` calls at those boundaries.

## Fixes

- A lowercase name is no longer read as a type outside a module prefix, and a
  type keyword only matches a whole word (`Anyway` is not `Any`).
- Two types in a row without an operator are a syntax error.
- `typr build` fails on a type error instead of emitting R and succeeding.
- `validate_<Type>` checks the whole declared type of each field and column.
- Zero-argument functions no longer get a roxygen `@method` tag.
- Internal-generic primitives such as `names` and `dim` resolve without a stub
  that broke roxygen2 ("cannot set an attribute on a 'builtin'").
- Generated test files bind a module's non-method members (zero-argument
  functions, plain values); a single-file test build inside a project is
  refused, and stale generated tests are rebuilt.
