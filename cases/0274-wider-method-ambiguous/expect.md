# Two unrelated wider methods give none

`Cat` is both `Named` and `Aged`. Neither `label` is narrower, so `Cat` has no `label` method.

## Where

`crates/typr-core/src/processes/type_checking/interface_satisfaction.rs` (`wider_method`),
`rfcs/0000-methods-on-wider-types.md`.
