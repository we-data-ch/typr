# 0198 — data-frame bound: column access in the body

```typr
let positives <- fn(d: df[#N]{a: int}): df[#M]{a: int} { let x <- d$a; d };
```

`typr check` reports `Cannot access field 'a': type __RIGID_0 is not a record`. The same with a
fixed row count (`df[3]{age: int}` in parameter and return) and for writes (`d$age <- [1, 2, 3]`).

## Ce qui DEVRAIT se passer

RFC-0035 (accepted, "Data frames keep their columns"): inside the body, `d` is a rigid type bound
by `df[#N]{a: int}`, so `d$a` is `[#N, int]`, as for the record bound, where
`fn(x: list{a: int}): list{a: int} { x$a <- 0; x }` already checks. 0136 only covers the caller
side (`d2$label` after the call), which is why this was not caught.

## Où

Probably `crates/typr-core/src/processes/type_checking/dollar_access.rs`: the `$` arms match
`Type::Record` and `Type::Vec(VecType::DataFrame, ..)` after `reduce`, and the rigid generic of a
data-frame bound does not seem to reduce to its bound. Not investigated further. Found while
preparing `rfcs/0000-record-field-update.md`.
