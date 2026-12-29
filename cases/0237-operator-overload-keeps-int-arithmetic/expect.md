# Overloading * on (int, Money) must not change int * int

Defining `*` on `(int, Money)` emits the R method `*.integer`, which also receives `2 * 3`. The product was wrong and nothing was reported.

## What should happen

The declaration is refused with T077: only the first parameter selects the method, and `int` already belongs to the built-in `*`. The same holds for `num`, for their vectors, for a union that contains them, and for the comparison operators. `*` on `(Money, int)` stays valid, and so does a redefinition with the built-in signature.

## Where

`builtin_operator_error` in `crates/typr-core/src/processes/type_checking/overload_overlap.rs`. Before it, the overloads of a program were compared with each other only.
