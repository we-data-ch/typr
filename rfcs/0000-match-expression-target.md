- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet released
- **Start date:** 2026-12-26

# `match` on any expression

## Summary

The target of `match` can be any expression, not only a variable.

## Motivation

`match pick(n) { ... }` was a syntax error, forcing a throwaway `let`.

## Guide-level explanation

```typr
match pick(n) { .Red => 1, .Green => 2 }
match n + 1 { 1 => "one", _ => "other" }
match p$color { .Red => 1, .Green => 2 }
```

## Reference-level explanation

- **Syntax.** `match <expression> { <branches> }`. No new lexeme. The `{` that opens the
  branches ends the expression.
- **Typing rules.** Unchanged: the target is typed like any expression; exhaustiveness and
  pattern checks apply to its type.
- **Emitted R.** Unchanged: `match_val__ <- <expression>`, so the target is evaluated once.

## Drawbacks

A long target makes the opening line harder to read.

## Rationale and alternatives

Requiring parentheses would differ from Rust for no parsing gain.

## Gradual typing

No change: an untyped target behaves as an untyped variable does.

## Implementation checklist

- [x] case covering the new behaviour
- [ ] Documentation PR on `we-data-ch/typr.github.io`
- [ ] `Implemented in:` filled in above
