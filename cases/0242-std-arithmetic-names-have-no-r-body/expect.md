# add, minus, mul and div are callable, or not declared

`add`, `minus`, `mul` and `div` are declared in `configs/std/default.ty`, but no R method implements them. `add(1, 2)` type-checks and stops in R. An interface with a method named `add` is satisfied by `int` in the same misleading way.

## What should happen

The program prints `named arithmetic ok`. Removing the four declarations is the other honest fix, since the operators exist; this case must then be rewritten to expect a type error.

## Where

`crates/typr-cli/configs/std/default.ty` for the signatures, `crates/typr-cli/configs/src/std.R` for the missing methods.
