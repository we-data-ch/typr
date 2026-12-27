# overlapping-overloads-refused

Two overloads are accepted only when no value fits both, or when one first parameter is strictly
more specific than the other. A scalar and its vector have the same S3 class, so the pair compiles
to one method and is refused as well.

A call on a union needs one signature that takes the union. A partial application that leaves the
overloaded first parameter open needs a turbofish, unless the context names the type.

Before: every declaration was accepted; `f(1)` ran the vector version.
Code: `type_checking/overload_overlap.rs`, `partial_application.rs`.
