`(C) -> D` stands for `(A) -> B` when `A <: C` and `D <: B` (decision 0051). A function
passed to a call skipped this rule: `on_animal(animal, fd)`, `on_int(1, to_num)` and
`gen_bad(animal, fd)` were accepted, and the valid `gen_ok(dog, fa)` was typed `U`
instead of `Dog`.

The three bad calls must be refused, and the two valid ones accepted.

Fix: `get_gen_type` (`type_checking/mod.rs`), `verify_named_generics` and
`function_arguments_accept` (`type_checking/function_application.rs`), called from
`components/type/function_type.rs`.
