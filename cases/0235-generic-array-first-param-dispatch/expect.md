# A function whose first parameter is [#N, T] finds its method at run time

A function whose first parameter is `[#N, T]` type-checks, then stops in R with "no applicable method". `count_any` is emitted as `count_any.Array0` only, and a plain vector never has the class `Array0`. `[#N, Sg@A]` fails in the same way on an array of records. A generic array in second position works, and so does a first parameter `[#N, int]`.

`observed.txt` only shows the first failure, because R stops there.

## What should happen

The program prints `generic elements ok` and `bounded elements ok`.

## Where

`crates/typr-core/src/processes/transpiling/mod.rs`, `Lang::Let`: the `.default` fallback is emitted for `Foreign<T>` and pure interfaces, not for an array whose element is generic. The module export code has the same condition. Related: case 0043, for a bare `T`.
