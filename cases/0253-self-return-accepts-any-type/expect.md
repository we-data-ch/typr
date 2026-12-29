# A method that does not return Self does not satisfy `-> Self`

`Self` is a generic, and any type is a subtype of a generic. `twice: (int) -> char` therefore satisfied `` { twice: (Self) -> Self } ``, and `h(2)` had the static type `int` while R returned a `char`. The same hole let `int` satisfy `Fractional` although its `/` returns `num` (cases/0252).

## What should happen

`h(2)` is refused.

## Where

`signatures_compatible` in `crates/typr-core/src/processes/type_checking/interface_satisfaction.rs`.
