# state-set-rejects-well-typed-value

## What should happen

A write accepted by the type checker succeeds. Expected output: `from union`, `from base R`,
`41003`, `reached end`.

## What happened

```
State type mismatch: expected integer/Integer/Any, got character/Character/Any
```

`state()` stored `class(value)`, and `set.State` (`configs/src/std.R`) required every later value
to have an identical class vector. This is not the TypR type. Values of one type can carry
different R classes:

- the members of a union: `State<int | char>`, or the tags of `.Circle(num) | .Square(num)`;
- a value from base R and a TypR literal: `paste0(...)` is `character`, `"a"` is
  `character/Character/Any`.

## Fix

The guard is removed. The type of a write is checked statically, which
`cases/0202-state-set-accepts-wrong-type` had to repair first.

## What is no longer caught

Writes that escape the type checker are no longer stopped at run time:

- a value typed `Any` (`let x: Any <- "a"; set(s, x)` on a `State<int>`);
- a `State<int>` passed to a function that takes a `State<int | char>` and writes a `char`. The
  type checker accepts this call because `State` is covariant.
