- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** implemented, not yet released
- **Start date:** 2026-12-31

# Calling an array of functions

## Summary

An array of functions can be called like a function. If `fs` is `[f1, f2, f3]`, then `fs(10)` calls
each function with `10` and returns the array of results, in order. The functions must share one
signature, which the checker verifies when the array is built.

## Motivation

```typr
let f1 <- fn(x: int): int { x + 1 };
let f2 <- fn(x: int): int { x * 2 };
let fs <- [f1, f2];
let r <- fs(10);
```

`typr 0.7.2` rejects the call:

```
× Type error: Function fs<10> not defined in this scope.
```

The working form today is a `map` whose callback repeats the signature that `fs` already has:

```typr
let r <- fs.map(fn(f: (int) -> int): int { f(10) });
```

TypR already lifts a function over an array of arguments. This RFC adds the other direction: an
array of functions over one set of arguments.

## Guide-level explanation

Put functions of the same shape in an array, then call the array:

```typr
let add <- fn(x: int, y: int): int { x + y };
let mul <- fn(x: int, y: int): int { x * y };

let ops <- [add, mul];
ops(10, 3)        # [13, 30], of type [2, int]
```

Every function receives the same arguments. The result has one element per function.

The functions must agree on the number of parameters, their types and the return type. Parameter
names may differ.

For someone who knows R: `ops(10, 3)` is `lapply(ops, function(f) f(10, 3))`, simplified to a vector
when the results are scalars.

If the functions take an array, the array is passed whole to each one:

```typr
let total   <- fn(v: [3, int]): int { ... };
let largest <- fn(v: [3, int]): int { ... };
let stats   <- [total, largest];
stats([1, 2, 3])  # of type [2, int]
```

## Reference-level explanation

### Syntax

No new syntax and no new lexeme. `fs(10)` already parses as a call. The callee is a name, as in any
call today: `[f1, f2](10)` and `fs[2](10)` are not added.

### Typing rules

If `fs : [N, (A1, ..., Ak) -> R]` and the arguments match `A1, ..., Ak`, then
`fs(a1, ..., ak) : [N, R]`.

1. **The rule is a fallback.** It is tried only when no function named `fs` is in scope. If there is
   one, the call resolves to it, or fails with its usual error. R does the same: it skips
   non-function values when it looks up the name of a call. Every call this rule accepts is
   rejected today, so no valid program changes meaning.
2. **Arguments are checked once**, against the common signature, by the existing matching rules,
   except for the vector lift (next point).
3. **No lift on the arguments.** If the call would only match by lifting an argument, it is an error.
   With `f1, f2 : (int) -> int`, `fs([1, 2, 3])` is rejected.
4. **One level only.** An array of arrays of functions cannot be called.

### Prerequisite: the array must be homogeneous

The rule trusts the element type of `fs`, and that type is not reliable today. `[f1, g]` with
`f1: (int) -> int` and `g: (char) -> char` is accepted and typed `[2, fn(x: int) -> int]`, because
the homogeneity check compares only the category of each element type (case 0277).

An array literal of functions must therefore be rejected unless its elements have the same arity,
the same parameter types and the same return type, ignoring parameter names. This is equality, not
subtyping: decision 0033 leaves the policy for function subtyping open, and this RFC does not
settle it. Fixing case 0277 comes first and does not depend on accepting this RFC.

### Interaction with what already exists

- **Function parameters.** `fn(fs: [#N, (int) -> int], x: int): [#N, int] { fs(x) }` type-checks: the
  length is carried through.
- **Method syntax.** `x.fs()` means `fs(x)`, as for any function.
- **Rust target.** The call is reported as not compilable to `rust`.
- **Defaults and variadics.** A function type carries neither, so a call supplies every parameter.
- **S3 dispatch.** Each element is the generic of its function, so dispatch works as in a direct
  call. Case 0278 (a function whose first parameter is a function) does not block this RFC.

### Emitted R

```r
`r` <- typr_call_each(fs, 10L |> as.Integer())
```

with one helper added to `std.R`:

```r
typr_call_each <- function(fs, ...) {
  args <- list(...)
  caller <- parent.frame()
  map(fs, function(f) do.call(f, args, quote = TRUE, envir = caller))
}
```

The arguments are evaluated once, before the first call, even when `fs` is empty (`list(...)` forces
them). The calls start from the caller's environment: in a project, each file is loaded in its own
environment, and a plain `f(...)` written in `std.R` would not see the S3 methods of that file.

The result goes through the existing `map`, so scalars come back as an atomic vector and composite
values as a `typed_vec`. The example prints `11 20`, with one evaluation of the argument.

### Error messages

Wrong argument type or arity (code `T088`, also used by the lifting error below):

```
× Type error: `fs` is an array of functions `(int) -> int`; it cannot be called with (char).
```

An argument that would need lifting:

```
× Type error: `fs` is an array of functions `(int) -> int`; it cannot be called with ([3, int]).
  help: lifting does not apply here: a call on an array of functions passes its arguments whole to
        each function. To apply every function to every value, map over the values.
```

Mixed signatures (code `T010`, as for `[1, "b"]` today):

```
× Type error: the functions of this array have different signatures: (int) -> int and (char) -> char.
```

## Verdict changes

No existing witness covers calls on arrays. New witnesses:

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let f1 <- fn(x: int): int { x + 1 };
let f2 <- fn(x: int): int { x * 2 };
let fs <- [f1, f2];
let r: [2, int] <- fs(10);
```

```typr
#@witness RFC-0000
#@expect rejects T010
#@pending RFC-0000
let f1 <- fn(x: int): int { x + 1 };
let g <- fn(x: char): char { x };
let fs <- [f1, g];
```

`fs([1, 2, 3])` is already rejected today and must stay so.

## Gradual typing

A value of type `Any` does not trigger the rule: the checker must know that `fs` is an array of
functions. An array of unannotated lambdas works as far as their types are inferred.

## Drawbacks

- `fs(10)` no longer tells the reader whether `fs` is one function or several.
- In plain R, calling a list is an error. A TypR user who goes back to R will meet it.
- The gain over `map` is a shorter line, not a new capability.

## Rationale and alternatives

- **Do nothing.** `map` works. The cost is a callback that repeats a signature the checker knows.
- **Zip on array arguments**: `fs([1, 2, 3])` gives `f1(1), f2(2), f3(3)`. This matches R's
  element-wise habit, but it fails when lengths differ and hides that each function saw one value.
- **Product on array arguments**: every function on every value, typed `[3, [3, int]]`. It needs two
  levels of lifting, which TypR excludes elsewhere.
- **Error on array arguments (chosen).** Zip and product are both reasonable readings, so neither
  should be silent. Either can be added later without breaking code.
- **Emit `map` inline.** An argument with a side effect would run once per function, or need a
  temporary variable. The helper avoids both.

## Prior art

- **R**: `lapply(fs, function(f) f(10))`; `purrr::invoke_map` did this and was deprecated.
- **APL and J**: the fork, `(f g h) x`, applies several functions to one argument.
- **Haskell**: `sequence [f1, f2] 10`, and `[f1, f2] <*> [10]`. The applicative form is the product.
- **Julia**: broadcasting over functions needs an explicit form, `(|>).(10, [f1, f2])`.

## Unresolved questions

- Does a local array named like a global function deserve a warning, since the function wins?

## Future possibilities

- An explicit form for zip or product.
- Calling any expression, such as `fs[2](10)`.
- A record of functions, returning a record of results.

## Implementation checklist

- [x] Case 0277 fixed and frozen (prerequisite)
- [x] `cases/NNNN-slug/` covering the new behaviour (`0281`, `0282`)
- [ ] The witnesses above in `spec/witnesses/`, once the RFC has its number
- [x] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
