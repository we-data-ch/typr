- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-04

# `Any` as a dynamic escape hatch: field access, calls and iteration

## Summary

A value of type `Any` can be read with `$`, called like a function, and iterated with `for`.
Each of these operations is accepted without further checking, and its result is typed `Any`.
This extends RFC-0028 (calling untyped R functions) from named R functions to any `Any`-typed value.

## Motivation

Found while porting `typrtools` to pure TypR (typr 0.7.1). A value that comes from untyped R
(a generated registry, a callback, the result of an `@extern`) is `Any`, and three ordinary
operations on it are rejected, while the same body type-checks for a typed value:

```typr
let a <- fn(e: Any): Any { e$k };                       # case 0177
let d <- fn(e: Any, f: Any): Any { f(e) };              # case 0179
let a <- fn(x: Any): Any { let h <- 0; for (n in x) { h = 1; }; h };   # case 0173
```

The compiler says respectively `Cannot access field 'k': type any is not a record`,
`Function f<any> not defined in this scope` and `This expression doesn't type-check`
(the last one does not name the cause). The only way out today is to leave TypR.

## Guide-level explanation

`Any` is the low-safety end of the gradual dial. Whatever you do to an `Any`, TypR lets you do,
and what you get back is `Any` again:

```typr
let first_name <- fn(row: Any): Any { row$name };      # Any
let apply <- fn(f: Any, x: Int): Any { f(x) };         # Any
let total <- fn(xs: Any): Int { let s <- 0; for (x in xs) { s = s + 1; }; s };
```

To get safety back, annotate the result or narrow it: `let n: Int <- row$count;`.
To an R user: it behaves like plain R, and the checker stays out of the way.

## Reference-level explanation

- **`e$k` with `e: Any`.** Accepted, typed `Any`. The field name is not checked.
- **`f(args)` with `f: Any`.** Accepted, arguments unchecked, typed `Any`. This is the
  RFC-0028 rule applied to a variable instead of a named R function.
- **`for (n in x)` with `x: Any`.** Accepted; `n` is `Any`.
- **Emitted R.** Unchanged: `e$k`, `f(e)`, `for (n in x)`. Arguments of the call go through
  the usual erasure at the native boundary (RFC-0033).
- **Not changed.** A typed value still gets the current errors. Only `Any` is relaxed.
- **Error messages.** The `for` failure on a non-iterable type must name the cause
  (`type X is not iterable`), instead of `This expression doesn't type-check`.

## Verdict changes

Witnesses to add once accepted: cases 0173, 0177, 0179 move from OPEN to PASS. No existing
witness changes verdict.

## Gradual typing

This is the point of the RFC: unannotated and `Any`-typed code keeps working, with no
checking, and `Any` propagates. Nothing else in the type system changes.

## Drawbacks

`Any` spreads: one `Any` makes every dependent expression `Any`, and errors move to run time.
`e$k` on a typo'd field is silent.

## Rationale and alternatives

- **Keep rejecting.** Safe, but `Any` then has no usable operation except passing it along.
- **Return a fresh type variable instead of `Any`.** Would infer too much and hide the
  unchecked nature of the result.
- **Opt-in with a cast (`e as Record`).** Heavier; can be added later on top of this.

## Prior art

TypeScript `any` and Python's `Any` permit every operation and yield `any`. R itself has no
check. Julia's `Any` is a normal type with dynamic dispatch.

## Unresolved questions

- Does `$` on `Any` with a *refined* expected type (`let n: Int <- e$k`) check at run time?
- Should indexing `x[i]` and `x[[i]]` on `Any` follow the same rule? (Not covered by a case yet.)

## Future possibilities

A checked narrowing form for `Any`, and a lint that counts `Any` leaks per module.

## Implementation checklist

- [ ] `cases/0173`, `0177`, `0179` frozen
- [ ] `Implemented in:` filled in above
