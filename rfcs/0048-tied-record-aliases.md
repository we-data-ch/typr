- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-31

# Named record aliases that keep the caller's type

## Summary

`fn(p: Point): Point` returns the caller's own record, extra fields included, exactly as
`fn(p: list{x: int}): list{x: int}` does since `0035-record-bound-generics.md`. A function whose body
builds a new `Point` instead keeps today's plain type, and the compiler says so with a warning, not an
error. When two arguments sharing an untagged record type differ, the shared type falls back to the type
written in the signature. `exact Point` becomes valid, to state that a new `Point` is intended. The
emitted R does not change.

## Motivation

The same record behaves differently depending on whether it has a name (measured on `develop` at
`e2eb502` plus local changes, 2026-12-31):

```typr
type Point <- list { x: int };
type Tagged <- list { x: int, tag: char };
let a <- Tagged:{ x = 1, tag = "t" };

let f <- fn(p: list{x: int}): list{x: int} { p };
let g <- fn(p: Point): Point { p };
f(a)$tag;   # char
g(a)$tag;   # Type error: Point doesn't have a field 'tag'
```

The R that runs is open in both cases. For seven ways of writing such a function (`p`, `p$x <- 3; p`,
`list(...p, x = 3)`, `Self:{ x = 3, ...p }`, `Point:{ x = 3, ...p }`…), the value returned for `a`
still has the field `tag` and the class `c("Tagged", "Point", "list")`. Only the checker forgets it.

An alias that mixes a record and an interface (`type Both <- Point & Showy`) is already tied, because
it goes through the interface path. Adding an interface to an alias therefore changes its regime.

### Where interfaces and records should differ

| | Interface | Record, inline or named (this RFC) |
|---|---|---|
| In a parameter and in the return | tied | tied |
| Two parameters, not in the return | same type required | independent |
| Tied, arguments of different types | error | falls back to the written type |
| Only in the return | error (T017) | accepted: a plain value |
| The body returns a new value | error | alias: plain type and a warning; `list{...}`: error (T055, RFC 0035) |

The differences are justified. An interface may have `(Self, Self)` methods, so two occurrences must
agree; a record has none. A record type is also a concrete type that a value can have, so there is
always a valid common answer, and a function can build one from nothing.

## Guide-level explanation

*"The record type in your signature is a minimum. What the caller passes comes back out with all its
fields."* This teaching line of RFC 0035 now holds whether or not the record has a name.

```typr
let shift <- fn(p: Point): Point { Point:{ x = p$x + 1, ...p } };
shift(a)$tag;                    # char
```

Two different records share what they have in common:

```typr
let pick <- fn(p: Point, q: Point): Point { q };
pick(a, a)$tag;                  # char: both are Tagged
pick(a, b);                      # Point: `a` is Tagged, `b` is Flagged
```

A function that builds a new record still works, and returns a plain `Point`:

```typr
let add <- fn(p: Point, q: Point): Point { Point:{ x = p$x + q$x } };
add(a, a);                       # Point: the sum of two Tagged is not a Tagged
```

The compiler warns that the caller's other fields are lost. Copy the parameter (`...p`) to keep them, or
write `exact Point` to say that a new record is what you want; either one removes the warning.

An explicit tag is a requirement, not a guess: `fn(p: Point@A): Point@A` must return the caller's record
(T055 otherwise), and `fn(p: Point@A, q: Point@A)` rejects two different types.

## Reference-level explanation

### Syntax

`exact` accepts an alias as well as `list{...}` and `df[...]{...}`. The parser cannot resolve an alias,
so S024 stays for forms that can never be a record (`exact int`, `exact [N, T]`), and an alias that does
not reduce to a record or data frame becomes a type error with the same message. No lexeme changes. This
reverses a choice of RFC 0035 (*Syntax*, point 2), whose T055 help already suggests the invalid
`exact Point@A`.

### Typing rules

1. **Normalization** (`signature_normalization.rs`). An untagged, non-opaque alias that reduces to a
   `Record` or a data frame, present both in a parameter and in the return type, at any depth, is a *candidate* for
   `Bounded(<alias name>, alias)`; rule 2 decides. Aliases are matched by name: `Point` and a structurally equal
   `Coord` are not tied. Parameters absent from the return keep plain width subtyping.
2. **Body.** One rigid variable per id. The following stay typed as that variable: the parameter itself,
   a write to a field of the bound, and a copy (`list(...p, …)`, `Self:{ …, ...p }`, `Point:{ …, ...p }`,
   and the static `..p`) that only overrides fields of the bound.
   - The body is checked with the candidates tied. If that succeeds, the function is tied.
   - Otherwise it is checked again with the plain signature, as today. The errors reported are those of
     this second check only. If it succeeds, the function has its plain type and the warning is emitted.
   - A tag written by the author (`Point@A`) is never a candidate: no second check, T055 is an error.
   - In a recursive function, each check sees the function with the signature being tried.
   - The result is all or nothing per function: one candidate that fails unties them all.
3. **Rigid below its bound.** `Rigid(A) <: T` when the bound of `A` is `<: T`. The call filters must
   apply it too, not only `is_subtype_raw`.
4. **Joining branches.** `if (k) { p } else { Point:{ x = 2 } }` has type `Point`, never `A`. Rule 3
   makes this easy to get wrong: see *Prototype*.
5. **Call site.** Every field named by the bound takes the bound's type; the others are widened, as in
   RFC 0035. This must also apply when the bound is an alias.
6. **Fallback at the call.** If an untagged record id receives two different types, it is bound to the written bound.
   This is sound: every argument is a subtype of the bound, and the body was checked for any type below
   it. It also applies to `list{...}` and changes `cases/0134`. Explicit tags keep T049.
7. **The decision is stored in the function's type.** `instantiate_at_call` normalizes the raw signature
   again at every call and cannot see the body. A tied function must therefore be stored with explicit
   `Bounded` nodes, and the call site must not tie a bare record alias itself. Module exports, the build
   cache and the LSP hover read that stored type.

### Interaction with what exists

- **Interfaces and `Record & Interface` aliases** keep the rules of RFC 0034.
- **Opaque aliases** are never tied: their fields are not public.
- **Parametrized aliases** (`Box<T>`): out of scope for the first version, see *Unresolved questions*.
- **Declarations without a body** (`@f: (Point) -> Point`) are not tied: no body proves it. `Point@A`
  states it explicitly.
- **Inline records** keep RFC 0035: returning a new `list{...}` is T055, an error (`cases/0132`).

### Emitted R

Unchanged for functions that already compile.

### Messages

The fallback is a **warning**: it never fails `check` or `build`. Its code is the next free one of the
`T0xx` namespace when this lands.

```
⚠ `add` returns a new Point: the caller's other fields are lost
   ╭─[main.ty:1:44]
 1 │ let add <- fn(p: Point, q: Point): Point { Point:{ x = p$x + q$x } };
   ·                                    ──┬──   ──────────┬──────────
   ·                                      │               ╰── a new record, not `p` or `q`
   ·                                      ╰── callers get a plain Point
  help: to keep the caller's fields, copy the parameter: `Point:{ x = ..., ...p }`
        if a new Point is intended, declare `: exact Point`
```

The type checker has no general warning channel today. Warnings exist only for `#! gen` annotations
(`processes/schema/gen_annotations.rs`, with `Severity::Warning`) and R name collisions
(`r_name_lint.rs`). `TypeContext` needs a list of warnings beside its errors, printed by the CLI and
published by the LSP. The fallback itself does not depend on it, so the channel can land second, but both
belong to the same release: a silent fallback would hide the loss of fields.

T055 stays an error for `Point@A` and `list{...}`. Its help must name forms that parse: today it suggests
`exact Point@A`, which does not.

## Prerequisites

Bugs of the current behaviour, each with an open case. They stand on their own, and tying aliases
without them would break function composition:

- `0285`: a tied parameter cannot be passed where its bound is expected.
- `0287`: `Point:{ x = 3, ...p }` is rejected when `p: Point@A`.
- `0289`: **unsound.** With `Point@A`, the caller gets its own refinement back after the body wrote `-1`.

`0286` and `0288` are the matching defects on the interface side. They do not block this RFC.

## Prototype

A throwaway prototype (rules 1, 2 without `..p`, 3 in `is_subtype_raw` only, and 6) was run on
2026-12-31 against the same tree without it.

| Corpus | Result |
|---|---|
| `cases/` (142 passing) | 6 flip: `0003`, `0007`, `0008`, `0011`, `0134`, `0138` |
| Documentation blocks (303) | 16 fail |
| `spec/witnesses/` | no change (4 witnesses) |

- All 16 documentation failures are T055 on a function that builds a new `Point`: mostly the `+` and
  `scale` of the vectorization page and of its blog copy, so few distinct programs.
- `0134` and `0138` pin the rules this RFC changes. `0003` needs the static `..self`, `0008` builds a new
  record, `0007` returns an `as!` cast. `0011` fails on a `map` result and is not explained yet.
- The prototype **wrongly accepted** the `if`/`else` of rule 4, which the current compiler rejects.
  That needs a test before anything else.

This prototype reported a new record as an **error**, which is what led to the fallback of rule 2. The
fallback has not been prototyped. By construction it accepts every definition accepted today, so the 16
blocks should pass, with a warning. Callers can still be affected, because they see a more precise type:
`0011` may be such a case and must be explained first.

## Verdict changes

None: the four witnesses of `spec/witnesses/` give the same result with the prototype.

## Gradual typing

Unaffected. The rule only reads types the author wrote on both sides; unannotated parameters stay `Any`.

## Drawbacks

- **What a caller sees depends on the body.** Editing the body of `f` can turn `Tagged` into `Point` for
  its callers, and the error then appears at the call. The warning on the definition is what makes the
  cause findable. An author who wants a guarantee writes `Point@A`.
- **A warning on an ordinary idiom.** `fn(p: Point, q: Point): Point { new_point(...) }` is how anyone
  writes an operator, and the documentation teaches it. Each one will warn until it says `exact Point`.
- `exact Point` says more than the author means: closed, where they only want "a new `Point`".
- Aliases warn where `list{...}` errors: one difference between named and inline records remains.
- A body that falls back is checked twice, and nested functions multiply that cost.
- The fallback at the call turns some calls that were errors into a less precise type, and the error then shows up
  later, when a missing field is read.

## Rationale and alternatives

- **A new record is an error** (T055, as for `list{...}`). The signature alone would say everything. It was
  the first version of this draft and was rejected by the maintainer (2026-12-31): the prototype broke 16
  documentation blocks, all ordinary code.
- **Fall back without saying anything.** The loss of fields would only show at a distant call site.
- **Keep aliases opt-in** (`Point@A`, today). No breakage, but the default loses information and the
  named and inline forms keep disagreeing.
- **Copy the interface rule entirely** (one variable per name, even without a return). It would make
  `distance(p: Point, q: Point): num` reject two different kinds of points, for no benefit.
- **Keep T049 for records.** Consistent with interfaces, but it rejects calls that have a valid type, and
  that `fn(p: Point, q: Point): Point` accepts today.

## Prior art

- **R**: `modifyList`, `transform` and S3 methods on a subclass return the input with its extra fields and
  class. The runtime behaviour here is the same.
- **TypeScript**: `<T extends Point>(p: T, q: T) => T` must be written out, and `(p: Point) => Point` loses
  the extra fields. Inference fails on two different candidates rather than using the constraint.
- **OCaml, PureScript**: row variables keep the extra fields, at the price of a visible variable.

## Unresolved questions

Before acceptance:

1. Should `list{...}` follow the same rule (fallback and warning) instead of T055, so that both forms of a
   record agree? This text leaves RFC 0035 alone.
2. Is `exact Point` the right way to silence the warning, given that it also closes the type?

During implementation:

3. Parametrized aliases: tie on the name and equal arguments?
4. A type present as `Point` in a parameter and as `Point | null` or `[Point]` in the return: tied by
   rule 1, to be tested.

## Future possibilities

Extension in the return type (`list{..A, c: bool}`), already listed by RFC 0035, would apply to aliases.

## Implementation checklist

- [ ] Prerequisites `0285`, `0287`, `0289` fixed and frozen
- [ ] New cases: tied alias, body fallback and its warning, call fallback, `exact Point`, branch join
- [ ] `0134` revised; `0138` still passes, its description updated; `0011` explained
- [ ] Warning channel in the type checker, shown by the CLI and the LSP
- [ ] `typr syntax --check` (no lexeme changed)
- [ ] `syntaxe.md` and the vectorization page updated
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
