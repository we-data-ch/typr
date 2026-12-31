- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** partly, not yet released. Missing: literal widening in fields (rule 1), tuples, and the new messages
- **Start date:** 2026-12-31

# Arrays of records and tuples: every element must have the same type

## Summary

An array literal of records is accepted only if all its records have the same fields with the same
types. The same goes for tuples: same number of positions, same type at each position. Today the
checker looks at the first element and assumes the others match. When the records
differ on purpose, an annotation on the `let` says which type they share.

## Motivation

The homogeneity check of array literals (`are_homogenous_types`) compares the *category* of each
element type. "Is a record" is enough, whatever the fields. Measured with `typr 0.7.2`:

| Literal | Type given today |
|---|---|
| `[:{a = 1}, :{b = "x"}]` | `[2, list{a: 1}]` |
| `[:{a = 1}, :{a = "x"}]` | `[2, list{a: 1}]` |
| `[:{a = 1}, :{a = 2, b = 3}]` | `[2, list{a: 1}]` |
| `[:{a = 1, b = 3}, :{a = 2}]` | `[2, list{a: 1, b: 3}]` |
| `[:{1, "a"}, :{"b", 2}]` | `[2, tuple{1, "a"}]` |

**A missing field gives a wrong result with no error.**

```typr
type Point <- list { x: int, y: int };
type Cube <- list { x: int, y: int, z: int };

let a <- [Cube:{x=3, y=4, z=5}, Point:{x=1, y=2}];
let r <- a.map(fn(p: Cube): int { p$z + 1 });
print(r);
```

This type-checks, runs, exits with code 0 and prints an empty second element:

```
typed_vec [2]
[1] 6
[2]
```

**An annotation does not help.** `let a: [2, Point] <- [Point:{x=1, y=2}, :{b="x"}]` is accepted,
because the annotation is compared with the type inferred from the first element.

**Two named types are confused.** `[Point:{...}, Size:{...}]`, where both have fields `x` and `y`, is
typed `[2, Point]`. Calling a `Point` method on the elements stops in R on the `Size`.

**A valid array is refused.** Literal values are widened at the top level (`[1, 2]` is `[2, int]`)
but not inside a record. `[:{a = 1}, :{a = 2}]` is typed `[2, list{a: 1}]`, and mapping
`fn(p: list{a: int}): int` over it is rejected. With `a = u`, `u: int`, the same code works.

## Guide-level explanation

All records in an array have the same fields, with the same types:

```typr
let people <- [:{name = "Ann", age = 31}, :{name = "Bo", age = 28}];
# [2, list{name: char, age: int}]
```

A missing field, an extra field or a different type is an error:

```typr
let people <- [:{name = "Ann", age = 31}, :{name = "Bo"}];
# Type error: element 2 has no field `age`
```

If the records differ on purpose, annotate the array with what they have in common:

```typr
let named: [2, list{name: char}] <- [:{name = "Ann", age = 31}, :{name = "Bo"}];
```

Only `name` can then be read from the elements.

Tuples follow the same rule, by position instead of by name:

```typr
let pairs <- [:{"Ann", 31}, :{"Bo", 28}];   # [2, tuple{char, int}]
let wrong <- [:{"Ann", 31}, :{28, "Bo"}];   # Type error
```

For someone who knows R: an array of records is a list of lists with the same names, which is what
`do.call(rbind, ...)` expects. R does not check it, TypR does.

## Reference-level explanation

### Syntax

Unchanged.

### Typing rules

**Without an annotation**, for a literal `[e1, ..., en]` whose elements are records:

1. Literal field types are widened, at every depth: `list{a: 1}` becomes `list{a: int}`.
2. If every element has the same named type, that name is the element type (`[2, Point]`), as today.
3. If the elements are anonymous, or are a mix of anonymous records and *one* named type, they must
   have the same field names, in any order, and the same type for each field. The element type is
   the structural record, as today for such a mix.
4. If they use two different named types, the literal is rejected, even when the fields are the same.
5. Anything else is rejected, as an error from the first release that ships this RFC, with no
   warning period.

For tuples, read "position" for "field": the elements must have the same number of positions and the
same type at each one, and order matters. A tuple and a record never match.

**With an annotation** `let a: [N, T] <- [e1, ..., en]`, each element is checked against `T` on its
own, with the subtyping rules a single value already follows. Extra fields are therefore allowed, a
missing field is not. The type of `a` is `[N, T]`.

### Interaction with what already exists

- **Unions.** `[.Circle(1), .Sq(2)]` annotated `[2, Shape]` is accepted today and stays so: each
  element is a `Shape`. Unannotated arrays of tags are covered by
  `0000-arrays-of-tags.md`, and nested arrays by `0000-nested-arrays.md`.
- **Interfaces.** `[c1, r1]` with two types that satisfy `Object` needs the annotation `[2, Object]`.
- **Array covariance.** `[Circle] <: [Object]` (case 0010) is unchanged. This RFC is only about how a
  literal gets its type.
- **RFC 0035.** It concerns records passed to functions. Its `exact` form is not needed here.
- **Arrays of functions.** Case 0277 has the same cause, and `0000-call-array-of-functions.md`
  depends on its fix. The two fixes share `are_homogenous_types` but can land separately.

### Emitted R

Unchanged. Programs that are still accepted compile to the same R.

### Error messages

All use code `T010`, as `[1, "b"]` does today.

```
× Type error: the records of this array do not have the same fields.
  Element 1 is list{name: char, age: int}; element 2 has no field `age`.
  help: annotate the array with the fields they share, e.g. `[2, list{name: char}]`.
```

```
× Type error: field `a` has different types in this array: int in element 1, char in element 2.
```

```
× Type error: the tuples of this array have different types at position 1: int in element 1, char in
  element 2.
```

```
× Type error: this array mixes `Point` and `Size`.
  help: they are different types, even though their fields match. Annotate the array to choose one.
```

## Verdict changes

No existing witness covers arrays of records. New witnesses:

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
let a <- [:{a = 1}, :{b = "x"}];
```

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
type Point <- list { x: int, y: int };
type Size <- list { x: int, y: int };
let a <- [Point:{x=1, y=2}, Size:{x=3, y=4}];
```

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
let a <- [:{1, "a"}, :{"b", 2}];
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let a <- [:{a = 1}, :{a = 2}];
let r <- a.map(fn(p: list{a: int}): int { p$a + 1 });
```

`let a: [2, list{x: int}] <- [:{x = 1}, :{x = 2, y = 3}];` compiles today and must keep compiling.

## Gradual typing

A field of type `Any` matches any type, and the field of the element type is then `Any`. To opt out
for the whole array, annotate it `[N, Any]`.

## Drawbacks

- **It breaks code that compiles today.** Arrays of records with optional fields, common in code
  ported from R, need an annotation. Programs that only read the shared fields worked and are now
  rejected until annotated.
- Rule 4 rejects two types with identical fields, although TypR compares records structurally
  elsewhere.

## Rationale and alternatives

- **Warn for one release first.** Gentler, but the code it would spare can already return wrong
  results without saying so.
- **Do nothing.** Wrong results with no error remain possible. This is the strongest argument for
  the change.
- **Keep the fields all records share** and accept the literal. It is sound, but a misspelled field
  name silently disappears from the type, and the error shows up far from the mistake. The
  annotation gives the same result, on request.
- **Infer a union of the record types.** It is sound, but every read then needs a `match`.
- **Accept two named types with equal fields, as a structural record.** The elements would then be
  passed where a `Point` is expected, and method dispatch would fail in R as it does today.

## Prior art

- **R**: no check. `rbind` on data frames stops on different names; `dplyr::bind_rows` fills with `NA`.
- **TypeScript**: infers a union of the object types, with missing fields as optional.
- **Rust, Elm, OCaml**: every element must have the same type, as proposed here.

## Unresolved questions

- Should the expected type also come from a function parameter (`f([...])` with `f: ([#N, Point])`)?
  This RFC uses only the annotation of a `let`.

## Future possibilities

- Optional fields in record types, which would make most annotations unnecessary.
- Building a data frame from an array of records.

## Implementation checklist

- [ ] `cases/NNNN-slug/` for the missing field, the ignored annotation and the refused valid array
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
