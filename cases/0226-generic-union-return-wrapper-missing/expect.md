# The class wrapper of a generic union is called but never emitted

`half` returns `Option<int>`. The emitted body ends with `|> as.Option()`, but no `as.Option` is defined, so R stops with "could not find function". A user-declared `type Opt<T> <- .Some(T) | .None;` fails the same way with `as.Opt`; the non-generic `type Opti <- .Some(int) | .None;` works, because `as.Opti` is emitted in `R/types.R`.

## What should happen

The program prints `some`. Every `as.<Alias>()` the transpiler calls has a definition, including when the alias takes type parameters.

Found while designing `rfcs/0000-custom-operators.md`: it blocks a Kleisli operator over `Option`.
