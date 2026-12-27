# union-parameter-dispatch

A function whose first parameter is a union is emitted as one method named after the union
(`kind.Union0`). A value carries the class of its member, never that name, so the call failed with
"no applicable method". The method is now also bound under the class of each member
(`kind.Car <- kind.Union0`), except the members that have their own overload (`Dog`).

`[1, NA, 3]` has type `[3, int | NA]`, and a union satisfies an interface its members satisfy.
Code: `union_member_classes` in `transpiling/mod.rs`, `atomic_array_elem` in `context/vartype.rs`.

`nine([1, 2, 3])` was called on the whole vector because its body is element-wise, and answered a single 9:
a body must also use every parameter (`type_checking/vectorizability.rs`).
