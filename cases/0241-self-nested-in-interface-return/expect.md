# Self is replaced inside a generic type and in a field that is read

In an interface method, `Self` is only replaced when it is the whole parameter or the whole return type. `Option<Self>` stays `Option<SELF>`, and a field of type `Self` read from a returned record is still `SELF`, so no method can be called on it. This blocks an iterator step, `Parse` and `TryFrom`.

## What should happen

The program prints `nested self ok` and `self field ok`.

## Where

`Type::replace_function_types` in `crates/typr-core/src/components/type/mod.rs` compares each parameter and the return type with `==` and does not go down into them.
