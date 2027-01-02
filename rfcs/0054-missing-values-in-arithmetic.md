- **Status:** accepted
- **RFC PR:** n/a (validated in session)
- **Tracking issue:**
- **Implemented in:**
- **Start date:** 2027-01-02

# Missing values in arithmetic

## Summary

`num | na` and `[num | na]` can be used in arithmetic and comparisons, and the result says that it may
be missing. `[num | na]` no longer needs inner parentheses.

## Motivation

Found while porting the R package `hms` to TypR. A vector with missing values has two possible types
today, and neither works:

- `[num]` accepts an R vector that holds `NA`, silently.
- `[(num | na)]` is honest, but refuses every operation: `xs * 2.0` is `No signature of '*'` (T042).

`[num | na]` itself is a syntax error, reported as a missing semicolon.

## Guide-level explanation

```typr
let double_all <- fn(xs: [num | na]): [num | na] { xs * 2.0 };
```

A missing value stays missing, as in R. To get a `num` back, test the value or give a replacement;
a function that returns `num` cannot return `xs[[1]] * 2.0` if `xs` may hold `na`.

## Reference-level explanation

**Syntax.** Inside `[ ]`, a union needs no parentheses: `[T | U]` is `[(T | U)]`, and `[n, T | U]` is
`[n, (T | U)]`. The parenthesized form stays valid.

**Typing rules.** For `+ - * / %%` and unary `-`, with `T` the result type of the operation without `na`:

| Operands | Result |
|---|---|
| no `na` | `T`, as today |
| at least one `\| na` | `T \| na` |

Arrays follow the same rule on their element type. Comparisons give `bool | na`, which is not accepted
as the condition of an `if` or a `while`.

**Emitted R.** Unchanged: R already propagates `NA`. `Ops.Integer` must keep telling an `NA` operand
from an overflow, which it does today for a scalar.

**Error messages.** For a `bool | na` condition: "This condition may be `na`. Test it with `is_na()`
first."

## Drawbacks

Code that declares `| na` must handle it before an `if`.

## Rationale and alternatives

- Make `num` include `na`, as R does. This breaks the rule that an `int` or a `num` field refuses `NA`.
- Keep only the syntax change. It removes the surprise, but `| na` stays unusable for statistics.

## Resolved while implementing

- `is_na(x)` narrows a scalar `T | na` to `T` where it is false, `!is_na(x) && x > 0` included. The
  error message (T094) tells the user to write this, so it has to work.
- `%/%` and `!=` follow the same rules as the operators of the table. `x == na` is `bool | na`.
- `&&`, `||` and `!` refuse a `bool | na` operand, with the same message as `if`.
- A `[bool | na]` mask selects `[T | na]`: R gives an `NA` for each `NA` of the mask.
- `[num | na]` has the run-time representation of `[num]`, a bare vector without an R class of its own.
  A function overloaded on both follows the rule of colliding overloads (the last one that accepts
  the call).
- The literal `[1.0, na]` has the type `[2, num | na]`: the other elements must have one primitive type.
  `[na, na]` is a logical vector for R, accepted where a `[num | na]` is expected.

## Unresolved questions

1. Should `[num]` reject an `NA` that comes from R, at the boundary? Unchanged for now.
2. Do `sum`, `mean` and `max` on `[num | na]` return `num | na`, or require `na_rm`? Unchanged for now.
