# Parametrized interfaces refuse what cannot hold

Three refusals: an unused parameter (T087), a method generic found only in a return type (T087), and an implementation less general than the method, which only accepts `U = int`.

## Where

`validate_interface_generics` in `type_checking/mod.rs`, `explain_mismatch` in `interface_satisfaction.rs`.
