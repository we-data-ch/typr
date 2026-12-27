- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** working tree (branch `project-contracts`), not released
- **Start date:** 2026-12-27

# Rules where language features meet

## Summary

One rule decides every overlap between two features: **an overlap is refused at the declaration,
unless one of the two cases is strictly more specific**. This RFC applies it to overloading, lifting,
unions, records, interfaces and `Any`, and makes `$` the only way to read a field.

## Motivation

Each feature was sound alone; their combinations were not:

- `f(x: int)` and `f(x: [2, int])` compile to the same R method `f.integer`. The last one silently won.
- `f(x: Dog | Car)` type-checked, then failed in R with "no applicable method".
- A data frame was lifted row by row, then crashed at run time.
- A function whose body ignores its argument answered one value for a whole vector.

## Guide-level explanation

### Overloading

| Situation | Rule |
|---|---|
| Two first parameters share values, neither more specific | refused, T077 |
| `f(int)` with `f([n, int])` (same S3 class) | refused, T077 |
| A value fits two named records without being either | refused at the call, T078 |
| `int \| char` passed to separate `int` and `char` overloads | refused, T079: declare one on the union |
| Anonymous records of a union that overlap | refused, T084: tag or name them |
| `Any` passed to a typed function | refused, T080: write `f<int>(u)`, tested at run time |
| `\f(k = 1)` with `f` overloaded | type taken from the context (`map`), else T081: `\f<int>(k = 1)` |

### Lifting

`[1, NA, 3]` is a `[3, int | na]`. A function on `int` is not lifted over it. Lifting never satisfies an
interface, never enters the fields of a record, never goes through the rows of a data frame, and never
applies to a partial application (T082). A vector of `Any` needs a turbofish; each element is tested.

### Unions, records, interfaces

- A union satisfies an interface when all its members do, except for a method that takes `Self` twice.
- `{ a: int } & { a: char }` is refused: no value has this type.
- `.` calls a function and `$` reads a field. `p.name` is an error, T083.
- Embedding promotes concrete methods only. A blanket method the type already has is a reported conflict.

## Reference-level explanation

**Specificity.** Only the first parameter counts, since S3 dispatches on it. `A` is strictly more
specific than `B` when `A <: B` and not `B <: A`. Declaring identical parameters again is a redefinition.

**Emitted R.**

- A function on a union is bound under the class of each member that has no overload of its own:
  `` `f.Car` <- `f.Union0` ``.
- `f<int>(u)` with `u: Any` becomes
  `f.integer(typr_assert_type(u, "integer", ..., by = "typr"))`, in every build.
- A field read becomes `p[["name", exact = TRUE]]`: `$` in R also accepts the start of a name. The left
  side of `<-` keeps `$`, which is exact there.
- A function is called directly on a vector only if its body also uses every parameter.

## Verdict changes

Programs with overlapping overloads, implicit `Any` arguments or `p.name` reads no longer type-check.
Cases 0011, 0044, 0046, 0048, 0068, 0101 and 0103–0106 were rewritten with `$`. The rules are locked by
cases 0215–0218.

## Gradual typing

`Any` still flows into `Any`, generic and extern parameters. Only typed TypR functions need a turbofish.

## Drawbacks

Reading a field with `.` was accepted and documented, so existing projects must be edited. The emitted
field read is longer than `p$name`.

## Rationale and alternatives

The pair scalar/vector could be resolved statically, but the emitted S3 methods would still collide for
callers written in R. Union dispatch could be a generated type test instead of S3 methods; the aliases keep
decision 0034 (S3 is generated) and the overloads of individual members.

## Prior art

Rust: coherence and orphan rules, `Vec<T>` not implementing the traits of `T`. Julia: ambiguity errors.

## Unresolved questions

- **Open world.** An orphan rule between TypR packages needs a way for one TypR package to import another,
  which does not exist yet. Treating external S3 methods as `Any` with a warning must be reconciled with
  RFC 0028.
- **`.value` on a tag** stays accepted, as decided in the tag-value-accessor RFC, although `.` no longer
  reads fields.
- **`[1, int]`**, length 0, `mut`, and `5 / 2` are not decided here. `f<int>(u)` does not test the length of `u`.

## Future possibilities

A quick fix in the editor that turns `p.name` into `p$name`.

## Implementation checklist

- [x] Type checker, emitted R, language server completions
- [x] Cases 0215–0218 and unit tests
- [ ] Documentation site (`.` → `$` in examples, new error codes)
- [ ] `typr mcp` explanations for T077–T084
- [ ] Open world
