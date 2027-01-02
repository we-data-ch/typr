- **Status:** accepted
- **RFC PR:** n/a (validated in session)
- **Tracking issue:**
- **Implemented in:**
- **Start date:** 2027-01-02

# Indexing as operator interfaces

## Summary

`x[[k]]`, `x[ks]` and `x[[k]] <- v` become operators a type can define, as `+` is since RFC 0051. Each
one belongs to one interface. `x$name` stays a structural access that no program can redefine.

## Motivation

A definition of `` `[[` `` was accepted and satisfied an interface, but the brackets ignored it:

```typr
type Stack <- list { items: [int] };
let `[[` <- fn(stk: Stack, pos: int): int { let elems <- stk$items; elems[pos] };
`[[`(stk, 1);   # compiled
stk[1];         # Type error: Wrong indexing
```

Around it, `p$xs[1]`, `f()[1]` and `[1, 2, 3][2]` did not parse as an index, `v[1] = 5;` was read as a
comparison and changed nothing, and `m[1, 2]` made the transpiler panic.

## Guide-level explanation

"`v[2]` is the second element and `v[1:3]` a sub-vector. `v[[2]]` always means one element. Your own
type takes brackets once it defines them."

```typr
let `[[` <- fn(stk: Stack, pos: int): int { let elems <- stk$items; elems[pos] };
let `[[<-` <- fn(stk: Stack, pos: int, val: int): Stack { Stack:{ items = set_at(stk$items, pos, val) } };
stk[1];
stk[1] <- 50;
```

For an R user: `v[2]` gives the element, not a vector of length 1.

## Reference-level explanation

### Syntax

An index is a suffix: it applies to the whole expression on its left (`p$xs[1]` is `(p$xs)[1]`) and can
be repeated (`m[1][2]`). After a call or a literal, a space or a new line before `[` starts another
expression. The target of an assignment is a variable, its fields, then at most one index.

### Interfaces

```typr
type Index<K, V>    <- interface { `[[`: (Self, K) -> V };
type Slice<K>       <- interface { `[`: (Self, K) -> Self };
type IndexSet<K, V> <- interface { `[[<-`: (Self, K, V) -> Self };
```

### Typing rules

1. Arrays, tuples and `Any` follow the built-in rules. The type of `tuple[2]` or `rec[["age"]]` depends
   on the value of the index, which an interface cannot say.
2. `rec[["age"]]` with a literal name is `rec$age`.
3. Otherwise, `x[ks]` with `ks` a vector calls `` `[` ``. `x[k]` and `x[[k]]` call `` `[[` ``.
4. No definition for the type: T011.
5. An array takes as many indices as it has dimensions, and `x[[ ]]` never selects.
6. `x[i] <- v` replaces one element of an array, whose type does not change. On another type it calls
   `` `[[<-` ``. Writing a selection (`v[1:2] <- ...`) is refused (T095).

An alias is transparent (decision 0052): a definition on `Stack` holds for every record with the same
fields. Use `opaque` to give one type its own brackets.

### Emitted R

| TypR | R |
|---|---|
| `stk[1]` | `stk[[1L]]` |
| `stk[1:2]` | `stk[1:2]` |
| `m[1, 2]` | `m[[1L]][[2L]]` |
| `v[i] <- x` | `v <- set_at(v, i, x)` (R's `[[<-` would grow `v` with `NA`) |
| `stk[1] <- x` | `` stk <- `[[<-`(stk, 1L, x) `` |

The validator of a type that defines `` `[[` `` reads its fields with `.subset2()`, which does not
dispatch.

## Verdict changes

`v[1, 2]` on a one-dimensional array and `rec[-1]` compiled and are now rejected.

## Gradual typing

`x[k]` on `Any` is `Any`, and `x[k] <- v` on `Any` is R's own assignment.

## Drawbacks

- `v[2]` keeps a meaning that differs from R's.
- An S3 method of `[[` is visible to the R code that receives the value.

## Rationale and alternatives

- **Let programs define `$`.** A misspelled field would no longer be an error. `Record & Interface`
  already requires fields.
- **Follow R for `v[2]`.** Every existing program that reads an element would change type.

## Prior art

Rust has `Index` and `IndexMut`; Python has `__getitem__` and `__setitem__`.

## Unresolved questions

- `V` is not inferred from the implementation: `fn(src: Index<int, T>): T` returns `T`, not `int`.
- Arrays do not satisfy these interfaces yet.

## Implementation checklist

- [x] 1. Index suffixes, and the bugs listed above
- [x] 2. Brackets call the definitions of the program
- [ ] 3. Standard interfaces, inference of `V`, arrays as instances, closures
- [x] 4. Indexed assignment
- [ ] `syntaxe.md` updated in `typr.github.io`
