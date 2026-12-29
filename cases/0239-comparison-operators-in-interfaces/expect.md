# A primitive satisfies an interface that requires a comparison operator

An interface that requires `<` or `==` is satisfied by a record that defines the operator, but never by `int` or `char`. The same interface with `+` accepts `int`.

## What should happen

Both calls type-check and the program prints `comparison bounds ok`.

## Where

`typing_comparison` in `crates/typr-core/src/processes/type_checking/mod.rs` types comparisons with a rule of its own. The standard library has no signature for them, so interface satisfaction finds no function `<` on `int`. See also case 0240, the other side of this rule.
