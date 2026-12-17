- **Status:** accepted
- **RFC PR:** —
- **Tracking issue:** —
- **Implemented in:** unreleased (branch `project-contracts`)
- **Start date:** 2026-12-16

# Literal patterns in `match`

## Summary

A `match` branch can be a literal value: an integer, a number, a string or a boolean.
`match x { 1 => "one", 2 => "two", _ => "many" }` tests the value of `x`. Exhaustiveness is
checked against `bool` and against unions of literal types such as `"a" | "b"`.

## Motivation

`match` only tests tags, shapes and primitive types. On plain values it fails:

```typr
match x { 1 => "one", _ => "other" }     # syntax error
match x { "a" => 1, _ => 0 }             # syntax error
```

The error reported is "You forgot a semicolon", which does not help.

Booleans are worse. `true` and `false` are read as variable names, so each is a catch-all
binding. The program type checks and the emitted R does not parse:

```typr
let f <- fn(x: bool): int { match x { true => 1, false => 0 } };
```

```r
match_val__ <- x
{
  true <- match_val__
  1L |> as.Integer()
}
else
{
  false <- match_val__
  0L |> as.Integer()
}
```

Literal types already exist (`type Direction <- "north" | "south";`), but there is no way to
branch on one with an exhaustiveness guarantee. The only option is an `if` chain, which the
compiler does not check for missing values.

## Guide-level explanation

A branch can name a value. The branch runs when the scrutinee equals it.

```typr
let describe <- fn(n: int): char {
    match n {
        0 => "none",
        1 => "one",
        _ => "many"
    }
};
```

`int`, `num` and `char` have too many values to list, so such a match needs a catch-all (`_` or
a name). A name binds the value, as today:

```typr
match code { 200 => "ok", other => paste("status", other) }
```

When the type lists its values, TypR checks that you handled all of them:

```typr
type Direction <- "north" | "south";

let sign <- fn(d: Direction): int {
    match d {
        "north" => 1,
        "south" => -1
    }
};
```

The same applies to `bool`: `true` and `false` together cover it.

For an R user: this is `switch()`, except that it works on numbers and booleans too, it has no
fall-through, and forgetting a case is a compile-time error when the type lists its values.

## Reference-level explanation

### Syntax

New alternatives for a match pattern:

| Pattern | Examples |
|---|---|
| integer | `0`, `42`, `-1` |
| number | `1.5`, `-0.5` |
| string | `"a"`, `'a'` |
| boolean | `true`, `false` |

Boolean spellings are those the expression parser already accepts. They are tried before the
variable pattern, so `true` can no longer be a binding name in a pattern. A name stays a binding:
it is never compared with a variable of the same name in scope.

No lexeme is added, so the syntax manifest does not change.

### Typing rules

Let `S` be the reduced type of the scrutinee, and `base(T)` the primitive type of a literal type
`T` (`base(1)` is `int`).

1. **Compatibility.** A literal pattern `v` is accepted if `v` belongs to some member of `S`:
   - a member is a primitive type equal to `base(v)`;
   - a member is the literal type `v`;
   - `S` is `Any`.
2. **Single literal.** When `S` is one literal type and not a union, it is widened to its base
   for rule 1. `let x <- 1;` infers the type `1`, and `match x { 2 => ..., _ => ... }` must stay
   legal. This mirrors the treatment of a bare single tag.
3. **No implicit conversion.** An `int` literal does not match a `num` scrutinee, and conversely.
4. **Exhaustiveness.** Without a catch-all, the match is exhaustive only if every member of `S`
   is covered: a literal type by the same literal, `bool` by both `true` and `false`, a tag by
   its tag pattern. A member `int`, `num` or `char` is never covered by literals.
5. **Duplicates.** Repeating a literal is an error: the second branch cannot run.
6. **Scalars only.** A literal pattern requires a scalar scrutinee. A vector is rejected, since
   "equals" has no single answer for it.

The result type of the `match` is computed as today.

### Interaction with what already exists

- **Tags.** Literal and tag patterns can appear in the same match on a mixed union. See
  unresolved question 3.
- **Type patterns.** `"a" => ...` and `s as char => ...` can be combined. Branches are tried in
  order, so the literal goes first.
- **Rust target.** The IR already has `Pattern::Lit` and the backend accepts integers, booleans
  and strings. Number literals stay rejected on `rust`.

### Emitted R

```typr
match n { 0 => "none", 1 => "one", _ => "many" }
```

```r
{
  match_val__ <- n
  if (isTRUE(match_val__ == 0L)) {
    "none"
  } else if (isTRUE(match_val__ == 1L)) {
    "one"
  } else {
    "many"
  }
}
```

(Type tags on the results are omitted here.)

`isTRUE` makes `NA` fail every literal test, so it reaches the catch-all. A bare
`if (match_val__ == 0L)` would stop with "missing value where TRUE/FALSE needed".

A match proven exhaustive can still receive `NA` or a value from untyped R code. It ends with an
explicit failure instead of returning `NULL` silently:

```r
  } else {
    stop("match: no branch for this value")
  }
```

### Error messages

Non-exhaustive matches keep code `T033`, and an impossible pattern keeps `T034`. Duplicate and
non-scalar need new codes.

```
× Type error: match is not exhaustive, missing: "south"
  help: add a branch for "south", or a catch-all `_ => ...`

× Type error: match on `int` needs a catch-all branch
  help: add `_ => ...`

× Type error: pattern "a" can never match a value of type int

× Type error: branch `1` is repeated

× Type error: a literal pattern needs a scalar, found [3, int]
```

## Verdict changes

No existing witness changes verdict. New witnesses:

```typr
#@witness RFC-0000
#@expect compiles
let f <- fn(x: int): char { match x { 1 => "one", _ => "other" } };
```

```typr
#@witness RFC-0000
#@expect compiles
let f <- fn(x: bool): int { match x { true => 1, false => 0 } };
```

```typr
#@witness RFC-0000
#@expect rejects T033
type Direction <- "north" | "south";
let f <- fn(d: Direction): int { match d { "north" => 1 } };
```

```typr
#@witness RFC-0000
#@expect rejects T033
let f <- fn(x: int): int { match x { 1 => 1 } };
```

## Gradual typing

An unannotated parameter has type `Any`. Every literal pattern is accepted and a catch-all is
required, because nothing bounds the values.

## Drawbacks

- Equality on `num` is exact: `0.3` does not match `0.1 + 0.2`. R users know this trap, but a
  `match` makes it less visible than `==`.
- The meaning of `true` and `false` in a pattern changes. The only programs affected are those
  that used them as binding names; with two such branches they already emitted invalid R.
- A match on `num` or `char` invites long value tables that a named list would express better.

## Rationale and alternatives

- **Emit `switch()`.** It only dispatches on strings or positions, and its fall-through differs.
  An `if` chain covers every literal kind and matches the current output of `match`.
- **Use `identical()`.** TypR values carry S3 classes, so `identical(x, 1L)` can be false for
  equal values (decision 0044).
- **Booleans only, to fix the bug.** It leaves numbers and strings unsupported, and literal
  unions without exhaustiveness.
- **Do nothing.** `if` chains work, with no exhaustiveness check.

## Prior art

R has `switch()`, strings and positions only, returning invisible `NULL` when nothing matches.
`dplyr::case_match` compares values and yields `NA` by default. Rust allows literal patterns,
checks exhaustiveness, and removed float patterns for a time before restoring them without
`NaN`. Python's `match` has literal patterns and treats a bare name as a binding, a regular
source of confusion that TypR shares. TypeScript narrows literal unions in `switch`.

## Unresolved questions

1. Should `num` literals be allowed at all, given exact equality?
2. Should an `int` literal match a `num` scrutinee? This draft says no.
3. Tag patterns emit `match_val__[[1]] == 'Name'`, which is also true for the string `"Name"`.
   A union mixing strings and tags needs a stronger tag test.
4. Should `NA` be a pattern?
5. Should an exhaustive match keep the final `stop`, or emit the last branch as a plain `else`?

## Future possibilities

Or-patterns (`1 | 2 => ...`), ranges, guards, literals nested in tag and record patterns
(`.Some(0)`), and matching against named constants.

## Implementation checklist

- [x] `match_pattern` accepts literals (`processes/parsing/elements.rs`)
- [x] Typing, exhaustiveness and errors (`processes/type_checking/match_expression.rs`); the
      catch-all test must only see real bindings
- [x] `pattern_to_condition` and the final `else` (`processes/transpiling/mod.rs`)
- [x] Lowering to `Pattern::Lit` (`processes/ir/lower.rs`)
- [x] `cases/NNNN-slug/` covering the boolean bug and the new patterns
- [x] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [x] `Implemented in:` filled in above
