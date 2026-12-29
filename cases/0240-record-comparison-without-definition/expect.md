# Comparing two records without a definition of the operator is refused

`<` and `==` between two records type-check although no definition exists. R then stops with "comparison of these types is not implemented".

## What should happen

`typr check` refuses both lines with a type error. Defining `` `<` `` or `` `==` `` on the record makes them valid, as today.

## Where

`typing_comparison` in `crates/typr-core/src/processes/type_checking/mod.rs`: two operands of the same reduced type are comparable, whatever the type. The rule should be limited to types R can compare, and look for a definition otherwise.
