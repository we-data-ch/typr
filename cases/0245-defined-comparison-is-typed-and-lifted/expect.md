# A comparison defined on records follows its signature and is lifted

A definition of `==` or `<` was ignored by the type checker. Comparing two arrays of records type-checked and stopped in R, and `Qt < int` was refused even with a definition for it. Found while fixing case 0240.

## What should happen

The program prints `two arrays ok`, `array and value ok` and `mixed operands ok`.

## Where

`typing_defined_comparison` in `crates/typr-core/src/processes/type_checking/mod.rs`: a comparison that needs a definition is typed as a call to it, like `+`.
