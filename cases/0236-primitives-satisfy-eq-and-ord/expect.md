# sort and unique accept arrays of primitives

`sort([3, 1, 2])` and `unique([2.5, 2.5, 1.5])` are refused: `sort` wants `[#N, Ord]`, `unique` wants `[#N, Eq]`, and no function `compare` or `eq` exists for the primitives. The examples in `configs/std/ord.ty` do not compile, and `std.R` already handles atomic arrays.

## What should happen

The three calls type-check, and the last line prints `primitives sorted`.

## Where

`crates/typr-cli/configs/std/ord.ty` declares the interfaces without any implementation for `int`, `num`, `char` and `bool`. User definitions such as `let compare <- fn(a: int, b: int): int { a - b };` are enough to make the calls pass. The standard library must provide these functions with an R body: a signature alone would type-check and fail at run time, as in case 0242.
