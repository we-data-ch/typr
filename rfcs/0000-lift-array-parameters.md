- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-27

# Lifting over parameters that are arrays

## Summary

A function whose parameter is an array, such as `vec: [2, int]`, can be called with an array of such
arrays, `[N, [2, int]]`: the call is lifted and each step receives one row. An argument that already fits
its parameter is passed whole at every step, and its length no longer has to match the number of steps.
Lifting still removes exactly one level.

## Motivation

```typr
type Position <- list {
    position: [2, int]
};

let move <- fn(self: Position, vec: [2, int]): Position {
    self$position <- self$position + vec;
    self
};

let pos <- Position:{ position: [0, 4] };

[pos, pos].move([3, 4]);              # accepted: the same vector for both
[pos, pos].move([[3, 4], [5, 6]]);    # refused: one vector for each
[pos, pos, pos].move([3, 4]);         # refused: three positions, a vector of two
```

Both refusals are the same T042:

```
No signature of function 'move' matches this call.
Called with 2 argument(s): ([2, Position], [2, [2, int]])
```

They have two distinct causes in `FunctionType::lift_and_unification`
(`crates/typr-core/src/components/type/function_type.rs`):

1. An argument is replaced by its element only when the parameter is **not** an array. `[2, [2, int]]` is
   therefore compared whole with `[2, int]`.
2. The lengths of **all** the arguments must agree, including those passed whole. `[pos, pos].move([3, 4])`
   is accepted only because there happen to be as many positions as coordinates.

A function on a scalar lifts and a function on a small vector does not, although a vector of coordinates is
as much one value as an integer is. The workaround is an explicit loop, which lifting exists to avoid.

## Guide-level explanation

Write a function for one value. TypR compares each argument with its parameter:

| The argument | What happens |
|---|---|
| fits the parameter | passed whole, the same at every step |
| is an array whose elements fit the parameter | mapped: one element per step |
| neither | the call is refused |

```typr
[pos, pos].move([3, 4]);              # [2, Position]: 3, 8 and 3, 8
[pos, pos].move([[3, 4], [5, 6]]);    # [2, Position]: 3, 8 and 5, 10
[pos, pos, pos].move([3, 4]);         # [3, Position]
pos.move([[3, 4], [5, 6]]);           # [2, Position]: one position, two moves

let total <- fn(v: [2, int]): int { sum(v) };
total([[3, 4], [5, 6]]);              # [2, int]: 7, 11
```

Only one level is removed. With `f: (Position, int) -> Position`, the call
`[pos, pos].f([[3, 4], [5, 6]])` stays an error: one step would give `[3, 4]` to an `int`.

For someone who knows R: this is `Map(move, positions, list(c(3, 4), c(5, 6)))`, where the type of `vec`
tells TypR which arguments to iterate over and which go in `MoreArgs`.

## Reference-level explanation

### Syntax

No change.

### Typing rules

Lifting remains the last resort: a direct match is always tried first. For an argument of type `A` and a
parameter of type `P`, both with non-opaque aliases reduced:

1. If `P` is an array type and `A <: P`, the argument is **held**.
2. Otherwise, if `A` is `Kind[N, E]` and `E <: P`, the argument is **mapped**, with length `N`.
3. Otherwise, if `A <: P`, the argument is held.
4. Otherwise the signature does not match.

At least one argument must be mapped. The result is `Kind[N, R]`, where `R` is the declared return type.

- **Lengths.** Only mapped arguments take part in the length check and in choosing `N`. Among them the
  rules do not change: known lengths are equal, or 1. `[pos, pos, pos].move([[3, 4], [5, 6]])` is refused.
- **Kinds.** Mapped arguments must share one kind (native `Vec` or array), as today. The kind of a held
  argument is irrelevant.
- **Order of 1 and 2.** Holding first keeps the meaning of calls accepted today. It applies to array
  parameters only. A parameter of type `T` or `Any` keeps today's rule, an array given to it is mapped.
- **Unsized parameters.** `[2, [2, int]]` is not a subtype of `[int]`, but `[2, int]` is: it is mapped.
- **Fixed lengths.** A parameter `[2, int]` is never widened. `[2, [3, int]]` does not fit it.

### Interaction with what already exists

- **Overloading.** No signature that matches directly is displaced. The refusals of
  `rfcs/0000-feature-interactions.md` (T077) are unchanged.
- **Data frames, records, interfaces, partial application.** Still never lifted, as in the same RFC.
- **Standard library.** The rule also applies to `@` signatures that take an array. Only calls refused
  today are affected.
- **Vectorizability.** A function whose body is element-wise is called directly on a whole vector. This
  shortcut must not apply when a mapped argument has an array parameter: the call needs one step per row.

### Reading one row at run time

One type has two representations today:

| Source | Emitted R | `x$data` |
|---|---|---|
| `[a, b]`, with `a` and `b` arrays | `typed_vec(a, b, dim = c(2, 2))` | two vectors |
| `[[3, 4], [5, 6]]` | `typed_vec(3L, 4L, 5L, 6L, dim = c(2, 2))` | four scalars, row by row |

`vec_apply` iterates over `x$data`, so the second form would give four steps. A helper in `std.R` returns
one entry per row for both, by comparing the length of `data` with `typed_dim`:

```r
typr_elements <- function(x) {
  dims <- attr(x, "typed_dim")
  if (length(dims) < 2 || length(x$data) != prod(dims)) return(x)
  rows <- unname(split(x$data, rep(seq_len(dims[1]), each = prod(dims[-1]))))
  rows <- lapply(rows, function(row) {
    if (length(dims) == 2 && all(vapply(row, is.atomic, logical(1)))) do.call(c, row)
    else do.call(typed_vec, c(row, dim = list(dims[-1])))
  })
  structure(list(data = rows), class = "typed_vec", typed_dim = dims[1])
}
```

The flat form also makes indexing wrong, independently of this RFC: `let x: [2, int] <- m[1]` type-checks
for `m <- [[3, 4], [5, 6]]` and `x` is `3`. That is a bug, to be recorded in `cases/`. If its fix gives
literals the first representation, the helper is no longer needed.

### Emitted R

`[pos, pos].move([[3, 4], [5, 6]])`, with the literal bound to `m` for readability:

```r
vec_apply(
  function(.typr_x1, .typr_x2) move(.typr_x1, .typr_x2),
  typed_vec(pos, pos, dim = c(2)) |> as.Array0(),
  typr_elements(m)
)
```

`[pos, pos, pos].move([3, 4])` keeps the shape emitted today for two positions; the held argument stays in
the closure:

```r
vec_apply(
  function(.typr_x1) move(.typr_x1, c(3L |> as.Integer(), 4L |> as.Integer()) |> identity()),
  typed_vec(pos, pos, pos, dim = c(3)) |> as.Array0()
)
```

`total(m)` returns a scalar per row, so the result is a plain vector:

```r
vapply(typr_elements(m)$data, function(.typr_x) total(.typr_x), integer(1), USE.NAMES = FALSE)
```

The transpiler recomputes which arguments are mapped (`lifted_signature`, `lifted_positions` in
`processes/transpiling/mod.rs`), and treats every array parameter as held. The checker and the transpiler
must share one function that classifies the arguments, or they will disagree.

### Error messages

T042 keeps its text and gains a help line when lifting removed one level and that was not enough:

```
No signature of function 'f' matches this call.
Called with 2 argument(s): ([2, Position], [2, [2, int]])
help: lifted over 2 elements, 'n' would receive [2, int], but it expects int
```

When the mapped lengths differ:

```
help: 'self' has 3 elements and 'vec' has 2: arguments lifted together need the same length
```

## Verdict changes

No existing witness covers lifting. New witnesses:

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let total <- fn(v: [2, int]): int { sum(v) };
let r: [2, int] <- total([[3, 4], [5, 6]]);
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let add <- fn(k: int, v: [2, int]): int { k + sum(v) };
let r: [3, int] <- add([1, 2, 3], [3, 4]);
```

These calls are refused today and must stay refused:

```typr
#@witness RFC-0000
#@expect rejects T042
let add <- fn(k: int, v: [2, int]): int { k + sum(v) };
let r <- add([1, 2, 3], [[3, 4], [5, 6]]);
```

```typr
#@witness RFC-0000
#@expect rejects T042
let twice <- fn(n: int): int { n * 2 };
let r <- twice([["a", "b"], ["c", "d"]]);
```

## Gradual typing

Nothing changes without annotations. An untyped parameter is `Any`, not an array type, so the new rule
does not apply to it.

## Drawbacks

- Some mistakes stop being errors. Passing `[[3, 4], [5, 6]]` where one vector was meant now compiles and
  returns `[2, Position]`. The error moves to where the result is used, or disappears if it is not.
- Changing a parameter from `int` to `[2, int]` can silently change which arguments are mapped.
- A reader needs the signature to know what is iterated over.

## Rationale and alternatives

- **Do nothing.** `map` with a closure covers one array of rows, but nothing concise pairs two arrays.
- **Recursive lifting**, removing as many levels as needed. `[pos, pos].f([[3, 4], [5, 6]])` would then have
  two defensible results, `[2, [2, Position]]` by pairing the outer level, or every combination. A wrong
  dimension would also compile. Refused.
- **Map first, hold second.** Equivalent for sized parameters, but it would change calls that work today
  when both readings are possible.
- **An explicit marker at the call site**, as in Julia. Clearer to read, but every lifted call in TypR is
  implicit, and array parameters would be the exception.

## Prior art

- **R:** `Map` and `mapply` iterate over all their arguments; constants go in `MoreArgs`. `mapply` recycles,
  a known source of silent errors.
- **NumPy:** generalized ufuncs declare a core signature, `(n),(n)->()`, and loop over the remaining
  dimensions. This is the same idea, with any number of levels.
- **Julia:** `move.(ps, Ref(v))` broadcasts explicitly, and `Ref` holds an argument.

## Unresolved questions

To settle before acceptance:

- Should the flat representation of nested literals be fixed first, instead of adding `typr_elements`?

Out of scope:

- With unknown lengths, `vec_apply` recycles 2 elements against 4 at run time, although the checker refuses
  this for known lengths.
- A lifted call sometimes emits `lapply` and returns a plain list instead of a `typed_vec`, for instance
  `pos.f([3, 4])`. `pos.move([[3, 4], [5, 6]])` must return a `typed_vec`.

## Future possibilities

An explicit form for lifting over several levels.

## Implementation checklist

- [ ] One classification of arguments (held, mapped) shared by the checker and the transpiler
- [ ] `typr_elements` in `std.R`, or the representation fix
- [ ] Help lines of T042
- [ ] `cases/NNNN-lift-array-parameters/`, run in R, with both representations of a nested array
- [ ] Rust target: same results, or an explicit refusal
- [ ] Documentation site: `philosophy/vectorization_by_design.md`, in the same release
- [ ] `Implemented in:` filled in above
