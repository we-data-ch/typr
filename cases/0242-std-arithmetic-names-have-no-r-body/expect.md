# add, minus, mul and div are not declared by the std

The std used to declare `add`, `minus`, `mul` and `div` with no R method behind them: `add(1, 2)` type-checked and stopped in R. An interface with a method named `add` was satisfied by `int` in the same misleading way.

## What should happen

The four names are not declared, since the operators exist. Calling one without defining it is a type error.

## Where

`crates/typr-cli/configs/std/default.ty` for the signatures, `crates/typr-core/src/components/context/vartype.rs` for the preloaded placeholders.
