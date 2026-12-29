# An operator defined in a module leaves the primitive operator usable

A module that defined `*` on a record made `2 * 3` stop in R with "no applicable method for '*' applied to an object of class integer", in the module and in the code around it. The same definition outside a module worked. A private operator, and a function named after another R primitive such as `length`, failed the same way.

## What should happen

The operators, `length` and the private operator work on the module's own types, and the primitives keep working on everything else. Each line prints `... ok`.

## Cause and fix

The module emission in `crates/typr-core/src/processes/transpiling/mod.rs` wrote the stub `` `*` <- function(x, ...) UseMethod("*") ``, which hid R's primitive. R's primitives already dispatch by themselves, so `is_internal_generic_primitive` (`crates/typr-core/src/utils/standard_library.rs`) now excludes them from the module stubs. `generic_functions.R` uses the same function.

The last module covers a second fault of the same code: the methods for the members of a union were exported without backticks (`Mix$+.Left`), which is not valid R.
