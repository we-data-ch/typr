- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** branch `project-contracts`, not released
- **Start date:** 2026-12-29

# `/` between two int returns num

## Summary

`a / b` with two `int` operands has type `num`, as in R. It had type `int`.

## Motivation

R computes `1L / 2L` as the double `0.5`. TypR typed the result `int`, so the static type was wrong on `r`, and `int` satisfied an interface such as `Fractional`:

```typr
let half: int <- 1 / 2;   # accepted, holds 0.5
```

## Guide-level explanation

`/` always gives a `num`, also between two integers. An integer is obtained with an explicit conversion.

```typr
let half: num <- 1 / 2;            # 0.5
let q: int <- as_integer(7 / 2);   # 3
```

## Reference-level explanation

- **Syntax.** Unchanged.
- **Typing rules.** The standard library signature `` @`/`: (int, int) -> int `` becomes `(int, int) -> num`. An `int` no longer satisfies `` { `/`: (Self, Self) -> Self } ``.
- **Emitted R.** Unchanged.
- **Rust target.** The operands of `/` are widened to `f64`, so both targets agree.
- **Error messages.** `let q: int <- a / b` reports `type int doesn't match type num`.

## Gradual typing

Unannotated code runs the same R. Only code that stored or passed the quotient as an `int` is refused.

## Drawbacks

It is a breaking change for programs that declare the quotient of two integers as `int`. There is no integer division operator (`%/%`) in TypR.

## Rationale and alternatives

The alternative was to keep `int` and emit `%/%`. The same text would then mean something else in TypR than in R. The maintainer chose `num` on 2026-12-29.

## Prior art

R and Julia return a floating-point number. Rust and C truncate. Python 3 moved from truncation to `/` for the float quotient and `//` for the integer one.

## Unresolved questions

Whether to add an integer division.

## Future possibilities

`%/%` as `(int, int) -> int`.

## Implementation checklist

- [x] `cases/0252-int-division-returns-num`
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
