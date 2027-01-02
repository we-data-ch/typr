- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** working tree, not released
- **Start date:** 2027-01-02

# Named arguments in calls

## Summary

`f(beta = 3, alpha = 1)` binds by name, and a parameter with a default value may
be left out wherever it stands.

## Motivation

Names were parsed, then ignored: arguments were applied by position (case 0306).
A call leaving out the first parameter found no method to dispatch on.

## Guide-level explanation

```typr
let minus <- fn(alpha: int, beta: int = 1, gamma: int = 0): int { alpha - beta - gamma };
minus(beta = 3, alpha = 100);   # 97
minus(100, gamma = 7);          # 92
```

## Reference-level explanation

- **Typing rules.** Named arguments are bound first, then the others fill the
  remaining parameters in order, as in R but without partial names. An unknown
  name is a T042 that lists the parameters. Functions of R, and variadic ones,
  keep R's own matching.
- **Emitted R.** Arguments are emitted in the order of the parameters; those
  after one left out are named. When the first is left out, the generic
  dispatches on the class of the only definition whose first parameter has a
  default.

## Drawbacks

With several such definitions, a call without the first argument stays ambiguous
and fails in R.

## Unresolved questions

- Should that ambiguity be a static error?
