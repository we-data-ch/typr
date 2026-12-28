+++
title = "split() is a compiler intrinsic emitting fixed strsplit and lifting element-wise"
status = "proposed"
date = "2026-12-28"
tags = ["stdlib", "transpiler", "rust"]
docs = ["crates/typr-cli/configs/std/default.ty", "crates/typr-core/src/processes/transpiling/mod.rs", "crates/typr-core/src/processes/rust_backend/mod.rs", "crates/typr-core/src/processes/rust_backend/runtime.rs", "cases/0222-split-native-fixed-vectorized/expect.md", "cases/0222-split-native-fixed-vectorized/case.toml"]
proposed_by = "agent"
+++

## Context

Base R's `strsplit()` has two sharp edges for TypR. (1) `fixed` defaults to
`FALSE`, so a separator like `"."` is a regular expression and splits every
character; a string splitter should treat the separator literally. (2) `strsplit`
returns a list and the existing stdlib fallback `strsplit.default <- function(s, d,
...) base::strsplit(s, d, ...)[[1]]` always takes the first element, which is
exactly what breaks vectorization: lifting a call over `[N, char]` would apply
`[[1]]` to the whole result instead of each element.

A user-facing string split is a common need (`"Jean;Marie".split(";")` with a
`[char]` result) and must work with TypR's existing element-wise vector
lifting (cases 0220/0221, RFC-0000-lift-array-parameters).

Evidence: `crates/typr-cli/configs/src/std.R` (`strsplit.default`),
`cases/0222-split-native-fixed-vectorized/`.

## Decision

We add `split` as a compiler intrinsic, not as a dispatched stdlib function.

- The stdlib declares `@split: (s: char, sep: char) -> [#N, char];` in
  `crates/typr-cli/configs/std/default.ty` (tier T1, `#! targets: r, rust`) and
  `typr std` regenerates the `.bin` artifacts.
- The R transpiler emits the scalar form
  `strsplit(s, sep, fixed = TRUE)[[1]]` directly for a call named `split` whose
  callee resolves to the stdlib (`is_an_untyped_function`). It emits the same
  expression lifted element-wise for vectorized calls (`lapply`/`seq_along` over
  the mapped positions), so `[[1]]` is applied per element, never to the whole
  list. No `split(...)` call is emitted into generated R.
- `split` is listed in `utils/standard_library::BLACKLIST` so no S3
  `UseMethod` stub is generated. This keeps `base::split` (factor dispatch,
  e.g. `split(df, df$group)`) reachable and avoids a name collision.
- The Rust backend implements `split` as a runtime intrinsic
  (`typr_rt::split`) with the same literal-separator / empty-string / trailing-
  separator semantics as R's `strsplit(..., fixed = TRUE)[[1]]`, and lifts it
  element-wise (`map`/`zip_with`) for vector arguments.

The separator is always literal (`fixed = TRUE`). Regex splitting is out of
scope.

## Alternatives considered

1. **Stdlib S3 function (`split.default` in `std.R`)**: the R is simple, but it
   generates a `UseMethod` stub that shadows `base::split` (a different,
   factor-based function), and the "always `[[1]]`" body is the original
   vectorization bug. Rejected.
2. **Native-vectorized R call (`strsplit(names, sep, fixed = TRUE)` as one
   call) wrapped into a tagged `typed_vec`**: faster in R, but it needs a second
   special case in `to_r_vec_function_app` and careful S3 tagging of irregular
   list results. The element-wise lift reuses the compiler's existing lifting
   machinery and keeps the scalar and vectorized shapes identical. Rejected for
   now; can be revisited as an optimization.
3. **Overload `strsplit` instead of adding `split`**: keeps the R name but
   inherits its confusing default-regex contract and its existing fallback.
   Rejected.

## Consequences

- `"Jean;Marie".split(";")` type-checks as `[char]` and compiles to
  `strsplit("Jean;Marie", ";", fixed = TRUE)[[1]]`; `c(...).split(";")` lifts
  element-wise and yields `[M, [#N, char]]`.
- `base::split` remains the dispatched factor-split function in R; there is no
  generated `split` generic.
- Adding another string intrinsic follows the same pattern (stdlib signature +
  BLACKLIST + transpiler intrinsic + rust runtime/intrinsic), which is slightly
  more code than a pure-stdlib helper but keeps the R emission exact.
- Reopen if we want regex splitting, a native-vectorized R fast path, or a
  non-blacklisted generic `split` that also covers factor splitting.

## User impact

New function: `split(s, sep)` splits a string by a literal separator and returns
the parts as `[char]`. It works with method syntax (`"a;b".split(";")`) and
vectorizes element-wise over `[N, char]` inputs. Unlike base R `strsplit()`, the
separator is literal (not a regex) and the scalar result is the parts vector
directly, not a one-element list.

## Revisions

- 2026-12-28: Filled in after implementation landed: intrinsic transpilation, blacklist, and Rust runtime; case 0222 freezes the R surface.
