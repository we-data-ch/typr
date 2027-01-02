- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** working tree, not released
- **Start date:** 2027-01-02

# Recursive tag unions

## Summary

A type alias may mention itself, so trees and expressions can be written directly.

## Motivation

`type Peano <- .Zero | .Succ(Peano);` was rejected with "Alias Peano not defined".

## Guide-level explanation

```typr
type Expr <- .Num(num) | .Add(list{ lhs: Expr, rhs: Expr });

let eval <- fn(ex: Expr): num {
  match ex { .Num(val) => val, .Add(pair) => eval(pair$lhs) + eval(pair$rhs) }
};
```

At least one case must not contain the type itself.

## Reference-level explanation

- **Syntax.** Unchanged. A tag still has one payload: `.Add(Expr, Expr)` is not
  accepted, a record is used instead.
- **Typing rules.** The alias is in scope in its own definition. Comparing two
  recursive types assumes the comparison in progress holds when it meets itself.
  A type with no base case, or that mentions itself outside of a tag, a record,
  an array or a function (`type Loop <- Loop;`), is rejected (T093).
- **Emitted R.** Same constructors and validators. The validator of a record
  field does not unroll a type it is already checking.
- **Error message.** ``No value of type `Bad` can be built: every case contains
  another `Bad`.``

## Drawbacks

Mutually recursive aliases remain rejected: the second is not defined yet.
A record field holding `null` is dropped by its constructor (case 0321), which
makes `list{ next: Node | null }` unusable until that is fixed.

## Unresolved questions

- Should tags take several payloads?
- Should mutual recursion be accepted within one module?
