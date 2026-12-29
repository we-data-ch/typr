# Named arguments and the dispatch stub

A TypR function is called through `f <- function(x, ...) UseMethod('f', x)`, which dispatches on its own `x`. In a function body the names were emitted as written, so:

- `glue(a, x = "last")` dispatched on `"last"` instead of `a` (no applicable method);
- `minus(v = a, u = 10)` left the stub's `x` missing.

When the first argument is named, or an argument is named `x`, the call is now written by position, each argument at the place of the parameter it names (`arguments_for_dispatch`, `transpiling/mod.rs`). A skipped default becomes an empty argument: `opt(a, x = "y")` gives `opt(a, , "y")`, and R uses the default of `q`.
