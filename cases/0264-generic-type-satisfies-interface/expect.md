# A generic type satisfies an interface

`Box<T>` is a `Boxy<T>` through `get_it: (Box<T>) -> T`, and `T` is inferred from the box (RFC parametrized interfaces).

## Where

`methods_named` in `type_checking/interface_satisfaction.rs`.
