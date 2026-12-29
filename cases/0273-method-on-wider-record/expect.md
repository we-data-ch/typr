# A function on a wider record is a method of a narrower one

The narrower record takes the method of the wider one, and its own method wins when it has one.

## Where

`crates/typr-core/src/processes/type_checking/interface_satisfaction.rs` (`wider_method`),
`rfcs/0000-methods-on-wider-types.md`.
