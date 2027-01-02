- **Status:** accepted
- **RFC PR:** n/a (validated in session)
- **Tracking issue:**
- **Implemented in:**
- **Start date:** 2027-01-02

# `%op%` binds as in R

## Summary

Operators written `%op%`, `%%` and `%/%` included, bind tighter than `*` and `/`
instead of looser than everything else.

## Motivation

`7 %% 2 + 2000` was read as `7 %% (2 + 2000)` and gave `7`. R gives `2001`.
Nothing reported the difference.

## Guide-level explanation

```typr
7 %% 2 + 2000;        # 2001
3000 + 2 * 7 %% 4;    # 3006: 2 * (7 %% 4)
7 %% 2 == 1;          # true
```

## Reference-level explanation

- **Syntax.** From loosest to tightest: logical, comparisons, `+ -`, `* / %`,
  `%op%`, then `as! in |> :: $ .`. `%op%` associates to the left.
- **Typing rules, error messages.** Unchanged.
- **Emitted R.** Unchanged for a given tree; the tree is the one R would build.

## Drawbacks

An expression that relied on the old reading without parentheses changes value,
such as `a %+% b * c`. It now means what it means in R.

Two differences with R remain: `|>` binds tighter than `%op%` (R puts them at the
same level), and the single `%` stays with `*` and `/` (R has no such operator).

## Unresolved questions

None.
