- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-16

# Extending a record-bound generic: does the caller's type survive `$::{}`?

<!--
  Opened for a later discussion (maintainer, 2026-12-16). Split out of
  rfcs/0000-record-field-update.md, which decides `$:{}` (update) and `$::{}` (extend) on plain
  records and data frames. Builds on RFC-0035 (accepted) and its "Future possibilities":
  "Extension in the return type".
-->

## Summary

RFC-0035 lets a function take a record or a data frame and give the caller's type back:
`fn(x: list{a: int}): list{a: int}` returns whatever record came in, extra fields included.
`rfcs/0000-record-field-update.md` adds `x$::{ g = v }`, which adds a field. This RFC decides
what type `x$::{ g = v }` has when `x` is such a bound parameter, and how a signature says
"the caller's type plus `g`". For data frames, that is a typed `mutate`.

## Motivation

```typr
let with_total <- fn(d: df[#N]{price: num, qty: int}): ??? {
  d$::{ total = d$price * d$qty }
};
let orders <- data_frame(price = [1.5, 2.0], qty = [2L, 3L], client = ["a", "b"]);
let t <- with_total(orders);
t$client;   # is `client` still known here?
```

There is nothing to write in place of `???` today. `df[#N]{price: num, qty: int}` makes it a
bound (RFC-0035), but then the body returns a value with an extra column, which is not `A`.
`df[#N]{price: num, qty: int, total: num}` is a plain type, so `client` is lost. At runtime, `t`
has all four columns either way.

## The question and its options

Inside the body, `x : A`, a rigid type bounded by `B` (RFC-0035).

- **A. The bound plus the new field.** `x$::{ g = v }` has type `B & {g: V}`, written out as a
  plain record (`list{a: int, g: bool}`). The caller's extra fields are lost in the type and kept
  at runtime. This is what `rfcs/0000-record-field-update.md` does in the meantime. Simple, no new
  syntax, but it cannot type `mutate`.
- **B. The caller's type plus the field, written with a type-level spread.** This is RFC-0035's
  "Extension in the return type": `fn(d: df[#N]{a: int}): df[#N]{..A, a_sq: num}`, where `A` is
  the tied id of the parameter. In the body, `d$::{ a_sq = … }` has type `{..A, a_sq: num}`, and
  the caller gets `df[#N]{a: int, label: char, a_sq: num}`. Needs a type-level `..A` (new syntax,
  and it reuses `..`, the nominal value spread) and a rule for naming the tied id when it was not
  tagged (`@A`).
- **C. Forbid it.** `$::{}` on a rigid bound is an error that points to `exact` or to building a
  new record. Safe, and it leaves the door open for B.

## Points to discuss

1. With B, what happens when `A` already has a field `g` that is not in `B`? The body cannot know
   (it only sees `B`), so `$::{ g = v }` cannot reject it statically. Options: the caller is
   rejected at the call site (`A` must lack `g`, PureScript's `Lacks`), or the new `g` silently
   overrides (`spread` semantics).
2. The implicit tie: in `fn(d: df[#N]{a: int}): df[#N]{..A, a_sq: num}`, which id is `A` when no
   `@A` is written? Should B require the tag?
3. Removal (`{..A, -c}`, `select`), mentioned in RFC-0035: same RFC, or later?
4. Updating with a value of another type (`x$:{ a = "s" }` when `B.a` is `int`) stays rejected by
   the update rule. Is a type-changing update (`transmute`-like) wanted on bounds?
5. Data frames first: is `mutate` (adding columns) the motivating case, and records second?

## Prerequisites

- `rfcs/0000-record-field-update.md` (`$:{}`, `$::{}`).
- cases/0198: inside a data-frame-bound function, `d$a` is rejected today
  (`__RIGID_0 is not a record`), against RFC-0035.

## Reference-level explanation, Drawbacks, Rationale, Prior art

To write once the options above are narrowed down. Prior art to look at: PureScript row
polymorphism (`Record.insert` with `Lacks`), TypeScript `T & { g: V }`, OCaml object types with
row variables, and dplyr's `mutate()`.
