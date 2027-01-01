- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-31

# Arrays of tags: the element type is the union of the tags

## Summary

An array literal that mixes tags gets the union of these tags as its element type:
`[.Circle(1), .Sq(2)]` is a `[2, .Circle(int) | .Sq(int)]`. Today it gets the type of its first
element. With an annotation, every element is checked, not only the first.

## Motivation

The homogeneity check of array literals compares the *category* of each element type. "Is a tag" is
enough, whatever its name and payload. Measured with `typr 0.7.2`:

| Literal | Type given today |
|---|---|
| `[.Circle(1), .Sq(2)]` | `[2, .Circle(1)]` |
| `[.Circle(1), .Circle("x")]` | `[2, .Circle(1)]` |
| `[.A, .B]` | `[2, .A]` |
| `[[.Circle(1)], [.Sq(2)]]` | `[2, [1, .Circle(1)]]` |

**A `match` misses a case with no error.** With `u: int`:

```typr
let a <- [.Circle(u), .Sq(u)];
let r <- a.map(fn(s: .Circle(int)): int { match s { .Circle(r) => r } });
print(r);
```

This type-checks, runs, exits with code 0 and returns `NULL` for the second element, in an array
typed `int`.

**An annotation only checks the first element.** With `type Shape <- .Circle(int) | .Sq(int);`:

```typr
let a: [2, Shape] <- [.Circle(1), .Foo(2)];     # accepted, `.Foo` is not a Shape
let b: [2, Shape] <- [.Circle(1), .Sq("x")];    # accepted, the payload should be an int
```

**A valid array is refused.** `[.Circle(1), .Circle(2)]` is typed `[2, .Circle(1)]`: the literal `1`
stays in the type.

## Guide-level explanation

Tags are made to be mixed, so an array can mix them:

```typr
type Shape <- .Circle(int) | .Sq(int);

let area <- fn(s: Shape): int {
  match s { .Circle(r) => 3 * r * r, .Sq(c) => c * c }
};

let shapes <- [.Circle(1), .Sq(2)];   # [2, .Circle(int) | .Sq(int)]
shapes.map(area)                      # [3, 4]
```

The array can be used wherever a `[2, Shape]` is expected. Write the annotation to have the compiler
reject a tag that is not a `Shape` where the array is built:

```typr
let shapes: [2, Shape] <- [.Circle(1), .Foo(2)];
# Type error: `.Foo(int)` is not a `Shape`
```

One tag name keeps one payload type: `[.Circle(1), .Circle("x")]` is an error.

## Reference-level explanation

### Syntax

Unchanged.

### Typing rules

**Without an annotation**, for a literal `[e1, ..., en]` whose elements are all tags, or unions of
tags:

1. Literal payload types are widened: `.Circle(1)` becomes `.Circle(int)`.
2. If every element has the same named type (`Shape`), that name is the element type, as today.
3. Otherwise the element type is the union of all the tags, each listed once, in order of first
   appearance. An array with a single tag gets that tag, not a union.
4. If one tag name appears with two payload types, the literal is rejected.
5. An array that mixes tags with other values (`[.Circle(1), 2]`) is rejected.

The inferred union is structural. The checker does not look for a named union with the same tags.

**With an annotation** `let a: [N, T] <- [e1, ..., en]`, each element is checked against `T` on its own.

Rejections are errors from the first release, with no warning period.

### Interaction with what already exists

- **`if` and `match`.** `if (b) { .Circle(x) } else { .Sq(x) }` already has type
  `.Circle(int) | .Sq(int)`. Arrays follow the same idea.
- **Named unions.** `[2, .Circle(int) | .Sq(int)]` is already accepted where `[2, Shape]` is expected.
- **Nested arrays.** The tags of all rows are merged: `[[.Circle(1)], [.Sq(2)]]` is a
  `[2, [1, .Circle(int) | .Sq(int)]]`. Lengths follow `0000-nested-arrays.md`.
- **Records.** They do not get a union (`0000-arrays-of-records.md`). A record has no tag to match
  on, so a union of records would be of little use.
- **Exhaustive `match`.** It now sees every tag of the array, so the `map` of the Motivation is
  rejected: `.Sq(int)` is not accepted by `fn(s: .Circle(int))`.

### Emitted R

Unchanged for the array itself. One existing bug matters here: a value whose union was inferred by
an `if` carries the class `Union0`, and a call to a function written for `Shape` finds no method
(case `inferred-tag-union-misses-named-union-method`). Mapping such a function over an array of tags
works today. The implementation must not give the elements a generated union class, or must fix the
case first.

### Error messages

All use code `T010`, except the annotated case, which uses the usual type mismatch.

```
× Type error: `.Circle` has two payload types in this array: int in element 1, char in element 2.
```

```
× Type error: this array mixes tags with other values: `.Circle(int)` and `int`.
```

```
× Type error: element 2 is `.Foo(int)`, which is not a `Shape`.
```

## Verdict changes

No existing witness covers arrays of tags. New witnesses:

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
let a <- [.Circle(1), .Circle("x")];
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let a <- [.Circle(1), .Sq(2)];
let b: [2, .Circle(int) | .Sq(int)] <- a;
```

Mapping a function on `Shape` over an unannotated `[.Circle(1), .Sq(2)]` compiles today and must keep
compiling.

## Gradual typing

An element of type `Any` makes the element type `Any`. No annotation is needed to mix tags, so
unannotated code keeps working unless one tag has two payload types.

## Drawbacks

- A misspelled tag (`.Cirlce(1)`) becomes one more member of the union. The error appears where the
  array is used, unless it is annotated.
- Records and tags follow different rules in the same syntax.
- Inferred types can get long in error messages.

## Rationale and alternatives

- **Do nothing.** A `match` can return `NULL` where the type says `int`.
- **Reject mixed tags without an annotation**, as for records. It is simpler and catches misspelled
  tags, but it breaks correct code (`shapes.map(area)` works today) and differs from `if`.
- **Find the named union with the same tags.** Two unions can have the same tags, and the type would
  depend on which declarations are in scope.

## Prior art

- **OCaml**: polymorphic variants do exactly this. ``[`A; `B]`` has type ``[> `A | `B ] list``, and
  long inferred types are a known cost.
- **TypeScript**: infers a union for the elements of an array literal.
- **Rust, Elm**: the tags belong to one declared type, so the question does not arise.

## Unresolved questions

- Should the union be shown under the name `Shape` in messages when it matches exactly one named
  union in scope?

## Future possibilities

- A warning when an inferred union differs from a named one by a single, similarly spelled tag.

## Implementation checklist

- [ ] `cases/NNNN-slug/` for the missed `match` case and the ignored annotation
- [ ] Case `inferred-tag-union-misses-named-union-method` fixed, or shown not to apply to arrays
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
