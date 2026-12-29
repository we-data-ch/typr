# Every data frame is Tabular

`nrow` and `ncol` are declared on `df[#N]{}`, and count as methods of every narrower data frame.

## Where

`crates/typr-core/src/processes/type_checking/interface_satisfaction.rs` (`wider_method`),
`rfcs/0000-methods-on-wider-types.md`.
