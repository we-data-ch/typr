# Two different literals of the same type can be compared

`"a" == "b"` and `true == false` are refused with "This expression doesn't type-check". The type of a literal is the literal itself, and neither of two different literals is a subtype of the other. `1 == 2` works because numbers have a rule of their own, and two equal literals work too.

## What should happen

Both operands are compared as `char`, or as `bool`. The program prints `literals compared`.

## Where

`typing_comparison` in `crates/typr-core/src/processes/type_checking/mod.rs`: the `comparable` test compares the reduced types without generalizing them (`Type::generalize`). `vectorized_comparison` has the same test on the element types.
