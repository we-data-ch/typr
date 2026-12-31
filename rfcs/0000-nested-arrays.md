- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-31

# Nested arrays: every row must have the same type

## Summary

A nested array literal is accepted only if all its rows have the same length and the same element
type, at every depth. Today the checker looks at the first row and assumes the others match. Rows of
different lengths stay possible with an annotation such as `[2, [int]]`.

## Motivation

The homogeneity check of array literals compares the *category* of each element type. "Is an
array" is enough, whatever the length and the content. Measured with `typr 0.7.2`:

| Literal | Type given today |
|---|---|
| `[[1, 2], ["a", "b"]]` | `[2, [2, int]]` |
| `[[1, 2], [1, 2, 3]]` | `[2, [2, int]]` |
| `[[1, 2], []]` | `[2, [2, int]]` |
| `[[], [1, 2]]` | `[2, [0, Empty]]` |
| `[[[1], [2]], [["a"], ["b"]]]` | `[2, [2, [1, int]]]` |

The type is wrong, so the error comes from R, or never comes:

```typr
let a <- [[1, 2], ["a", "b"]];
let r <- a.map(fn(v: [2, int]): int { v[1] + 1 });
# compiles; R stops: non-numeric argument to binary operator
```

```typr
let a: [2, [2, int]] <- [[1, 2], [1, 2, 3]];
print(a);
# compiles and prints two rows, `1 2` and `1 2`: the third value of the second row is gone
```

The second example also shows that the annotation is not checked against each row.

## Guide-level explanation

The rows of a nested array have the same length and the same type:

```typr
let grid <- [[1, 2, 3], [4, 5, 6]];    # [2, [3, int]]
```

A shorter row or a row of another type is an error:

```typr
let grid <- [[1, 2, 3], [4, 5]];
# Type error: row 1 has 3 elements, row 2 has 2
```

If the lengths differ on purpose, leave the inner length out of the annotation:

```typr
let groups: [2, [int]] <- [[1, 2, 3], [4, 5]];
```

For someone who knows R: the first form is a matrix, the second is a list of vectors. R's `matrix()`
recycles values when the lengths do not fit. TypR refuses instead.

## Reference-level explanation

### Syntax

Unchanged.

### Typing rules

**Without an annotation**, for a literal whose elements are arrays:

1. All rows must have the same length. This applies again inside each row, at every depth.
2. The innermost elements of *all* rows are then compared together, with the rule for their kind:
   scalars must have the same type, records follow `0000-arrays-of-records.md`, tags follow
   `0000-arrays-of-tags.md`, and functions must share one signature (case 0277).
3. An empty row `[]` has length 0, so it only matches other empty rows.
4. A length that is not a literal matches only the same length: two rows of type `[#N, int]` agree,
   a `[#N, int]` and a `[3, int]` do not.
5. Anything else is rejected, as an error, with no warning period.

**With an annotation** `let a: [N, T] <- [r1, ..., rn]`, each row is checked against `T` on its own,
with the subtyping rules a single value already follows. `[2, [int]]` therefore accepts rows of any
length, and `[2, [2, int]]` rejects a row of three.

### Interaction with what already exists

- **Mixed depth.** `[[1, 2], 3]` is rejected today and stays so.
- **Lifting.** `[pos, pos].move([[3, 4], [5, 6]])` relies on the type of the nested argument. It gets
  safer, and is otherwise unchanged.
- **Array covariance** (case 0010) is unchanged. This RFC is only about how a literal gets its type.

### Emitted R

This RFC does not change it, but it exposes an existing bug. `[[1, 2], [3, 4]]` is emitted flat, as
`typed_vec(1L, 2L, 3L, 4L, dim = c(2, 2))`, while `[u, v]` with two rows in variables is emitted as
`typed_vec(u, v, dim = c(2, 2))`. Both have type `[2, [2, int]]`, but `map` sees four scalars in the
first and two rows in the second. This is case `nested-array-literal-is-flattened`.

A flat vector with one `dim` cannot hold rows of different lengths, so `[2, [int]]` needs one element
per row. **The case must be fixed before, or together with, this RFC.**

### Error messages

All use code `T010`.

```
× Type error: the rows of this array have different lengths: row 1 has 3 elements, row 2 has 2.
  help: to allow rows of any length, annotate the array, e.g. `[2, [int]]`.
```

```
× Type error: the rows of this array have different types: int in row 1, char in row 2.
```

## Verdict changes

No existing witness covers nested arrays. New witnesses:

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
let a <- [[1, 2], ["a", "b"]];
```

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
let a <- [[1, 2], [1, 2, 3]];
```

`let a: [2, [int]] <- [[1, 2], [1, 2, 3]];` compiles today and must keep compiling.

## Gradual typing

A row of type `Any` matches any row, and the row type is then `Any`. To opt out for the whole array,
annotate it `[N, Any]`.

## Drawbacks

- It breaks code that compiles today. Rows of different lengths need an annotation, even in code
  that never reads past the shortest row.
- The checker compares every row, so a large literal costs more to check.

## Rationale and alternatives

- **Do nothing.** Wrong types, and values that disappear from the output.
- **Infer `[2, [int]]` when lengths differ.** It is sound, but a forgotten value in a matrix would
  silently turn it into a list of vectors, and the error would show up later. The annotation gives
  the same result, on request.
- **Fill short rows with `NA`.** The type of the elements would change without being asked for.

## Prior art

- **R**: `matrix(1:5, nrow = 2)` recycles with a warning; `rbind(1:2, 1:3)` does too.
- **NumPy**: made ragged arrays silently, deprecated it in 1.19, and made it an error in 1.24.
- **Julia**: `[1 2; 1 2 3]` is an error; `[[1, 2], [1, 2, 3]]` is a vector of vectors.
- **Rust**: `[[1, 2], [1, 2, 3]]` is an error; `Vec<Vec<i32>>` allows it.

## Unresolved questions

- Should `[N, [M, T]]` be emitted as an R matrix rather than a `typed_vec`? Out of scope here, but the
  fix of the flattening bug has to choose a representation.

## Future possibilities

- Matrix operations that rely on the row length in the type.

## Implementation checklist

- [ ] Case `nested-array-literal-is-flattened` fixed and frozen (prerequisite)
- [ ] `cases/NNNN-slug/` for mixed rows, different lengths and the ignored annotation
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
