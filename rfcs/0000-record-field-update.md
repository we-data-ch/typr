- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** current branch
- **Start date:** 2026-12-16

# Updating record fields: `$` writes, `$:{}` updates, `$::{}` extends

## Summary

A record field is changed in place with `r$f <- v`, or as an expression that can sit in a chain:
`r$:{ f = v }` returns `r` with **existing** fields updated, and `r$::{ g = v }` returns `r` with
**new** fields added. Each form rejects what the other one does, and its error message names the
other one. Around them:

- reassigning an unannotated record widens its literal fields, as `$` already does (Q1);
- a binding with an explicit type keeps that type when reassigned with a subtype (Q2);
- `.` is never a write target, and saying so gets a dedicated message (Q3);
- nested `$` writes retype the whole chain (Q5).

The maintainer's answers to Q1–Q5 were given on 2026-12-16 and are recorded under each question.

## Motivation

Everything below was compiled with the current `typr` (branch `project-contracts`, 2026-12-16).

| Code (after `let a <- :{ val = true };`) | Today |
|---|---|
| `a$val <- false;` | accepted; `a$val` is now `bool` (`field_write_retype`, cases/0130) |
| `a <- :{ ...a, val = false };` | **rejected**: `list{val: true} doesn't match list{val: false}` |
| `a.val <- false;` | **syntax error**: `Unknown element '<- false;'` |
| `a$b <- 3;` | rejected: field `b` doesn't exist (wanted) |
| `let c <- :{ ...a, b = 3 };` | accepted: the only way to add a field |
| `let c <- a$:{ val = false };` | accepted, emits `a$list(val = FALSE)`, which is **not valid R** |
| `let c <- a$:{ val = "s" };` | accepted: the field's new type is not checked |
| `let c <- a$:{ x = 1, y = 3 };` | only the **first** field of the list is considered |
| `let c <- a.:{ val = false };` | rejected with a confusing `Field 'a' doesn't exist` |

On a binding annotated with a named type:

```typr
type Pt <- list { x: int };
let a: Pt <- :{ x = 1 };
a$x <- 2;                  # a stays Pt
a <- :{ ...a, t = true };  # accepted, and a is now list{x: int, t: bool}: Pt is gone
```

The `$` write and the reassignment follow two different rules for the same intent. And there is
no way to change a field in the middle of a chain: the spread is a literal, it cannot follow `.`.

## Guide-level explanation

A record field is changed in one of three ways.

**In place**, with `$`. The field must exist, and the new value must fit its type:

```typr
type Settings <- list { verbose: bool, level: int };
let s: Settings <- :{ verbose = true, level = 1 };
s$verbose <- false;
s$level <- s$level + 1;

let cfg <- :{ db = :{ port = 5432 } };
cfg$db$port <- 6543;
```

**As an expression**, which leaves `s` alone and returns a new record. `$:{ }` updates fields that
exist, `$::{ }` adds fields that don't:

```typr
let quiet  <- s$:{ verbose = false };            # Settings
let traced <- s$::{ trace = true };              # list{verbose: bool, level: int, trace: bool}
let both   <- s$:{ level = 3 }$::{ trace = true };
```

Because they are expressions, they chain with `.` method calls:

```typr
let out <- s.normalize()$:{ level = 2 }.save();
s$:{ level = 2 }!;       # ≡ s <- s$:{ level = 2 };
```

Mixing them up is caught, and the message says which one to use:

```
s$:{ trace = true }      # Settings doesn't have a field 'trace' — to add it, write `s$::{ trace = true }`
s$::{ level = 2 }        # Settings already has a field 'level' — to change it, write `s$:{ level = 2 }`
```

**As a literal**, with the spread, which does both at once and checks neither:
`:{ ...s, level = 3, trace = true }`.

A binding written with a type keeps it: after `let s: Settings <- ...;`, `s <- s$::{ trace = true };`
is accepted (the value is a subtype), and `s` is still `Settings`. Without the annotation, `s`
takes the new type.

`.` reads a field (`s.verbose`) but never writes one: `s.verbose <- false;` tells you to write
`s$verbose <- false;`.

Teaching it to an R user: `$<-` is exactly what you know. `$:{}` and `$::{}` are a checked
`modifyList()` split in two, so that a typo in a field name is an error, not a new field.

## Reference-level explanation

### Q1. Widening literal fields when reassigning

**Decision (2026-12-16): A, widen recursively at reassignment.**

`eval_assign` (`type_checking/mod.rs:400`) widens the left type with `Type::generalize()` before
the subtype check (cases/0065). `generalize()` leaves records untouched, so `list{val: true}` stays
a singleton record. The fix: when the left type is an *anonymous* record, generalize its literal
fields, recursively into nested anonymous records, before the check and before the type is stored
back, the same way `field_write_retype` already does for one field. A named alias is left alone
(its fields are declared), and so is an `exact` record (RFC-0035, "Field types are generalized,
unless `exact`").

Rejected: widening at `let` (B), which would change every unannotated record and lose the
narrowing on literal fields; keeping it as is (C).

### Q2. An annotated binding keeps its declared type

**Decision (2026-12-16): A, for annotated bindings only, whatever their type.**

A binding introduced with an explicit type (`let a: Pt <- ...;`, `let x: num <- 1;`) keeps that
type for its whole scope. A reassignment `a <- e` is checked as today (`e` must be a subtype of
the declared type), but the context keeps the declared type instead of the type of `e`. The value
may carry extra fields at runtime; the type does not show them, the same as passing a wider record
to a `Pt` parameter.

An unannotated binding is retyped on reassignment as today: that is the flow rule of gradual
typing (cases/0065, 0130), and Q1 applies to it.

Implementation note: `Var` today carries only the current type. The context needs to remember
which bindings were declared with a type, and that type. This touches every reassignment, not
only records.

Rejected: always retyping (B, today), which reduces the annotation to a check on the first value;
never changing a record's shape (C).

### Q3. `.` is not a write target

**Decision (2026-12-16): A, reject with a dedicated error.**

`assign_target` (`parsing/mod.rs:987`) keeps accepting only `var ($ field)*`. A `.` chain followed
by `<-` gets its own message instead of `Unknown element`:

```
× Syntax error: `.` cannot be assigned to; write the field with `$`
   ╭─[main.ty:2:1]
 2 │ s.verbose <- false;
   · ────┬────
   ·     ╰── use `s$verbose <- false;`
```

The `Op::Dot` branches of `eval_assign` and `field_write_retype` are dead and are removed. The
`r.:{...}` merge arm of `dot_pipe_access.rs:121` goes with them (it follows from the same rule:
`.` reads or calls, `$` reads or writes), and `r.:{...}` gets a message pointing to `$:{}`/`$::{}`.

### Q4. `r$:{...}` updates, `r$::{...}` extends

**Decision (2026-12-16): two forms, each rejecting what the other does.** The maintainer's
proposal, refining option B of the first draft.

**Syntax.** After a `$`, a record literal introduced by `:{` is an update, and one introduced by
`::{` is an extension. The receiver is any expression that `$` accepts today (a variable, a call,
a `.` chain, another `$:{}`), so the two forms chain left to right like any `$` access.

```
update  ::= expr "$" ":{"  field_value ("," field_value)* ","? "}"
extend  ::= expr "$" "::{" field_value ("," field_value)* ","? "}"
```

`$::{` does not parse today (`Unknown element`), and `::` alone stays the historical alias of `$`
for `mod::member`: `$::{` is recognized as a whole, before `$` and `::` are tried as access
operators. No new lexeme is needed if the parser matches `$` then `::{`. The site's
`scripts/syntax-glossary.mjs` gloss for `::` should mention the new use.

A spread (`...x`) inside either literal is rejected: the literal lists the fields to change or add,
and the spread literal `:{ ...r, ... }` already exists for merging.

**Typing rules.** Let `r : R`, where `R` reduces to a record (an alias, an anonymous record, or an
`exact` record), and the literal lists `f1 = v1, …, fn = vn`.

| Form | Each `fi` must | Each `vi` must | Result type |
|---|---|---|---|
| `r$:{...}` | be a field of `R` | be a subtype of `R.fi` (declared type for an alias, widened for an anonymous record, as in Q1) | `R`, unchanged: alias, `exact` and record-bound generic (RFC-0035) all kept |
| `r$::{...}` | not be a field of `R` | anything | the anonymous record of `R`'s fields plus `fi: widen(type(vi))`. `exact` if `R` is `exact` |

Both reject a field listed twice, and an empty literal (`r$:{}`, which does nothing, is almost
certainly a mistake). A receiver that is not a record is rejected as `$` on a non-record is today
(`FieldAccessOnNonRecord`). A receiver of type `Any` gives `Any` (RFC "Any as a dynamic escape
hatch").

On a record-bound generic parameter (RFC-0035), `x$:{ a = 0 }` has the type of `x`, which is
exactly what makes it usable in `fn(x: list{a: int}): list{a: int} { x$:{ a = 0 } }`.
What `x$::{ g = v }` gives on such a parameter is left to a separate RFC
(`rfcs/0000-record-bound-extension.md`). Until then, its type is the bound's fields plus `g`.

**Data frames (decided 2026-12-16: included).** On `d : df[N]{c1: T1, …}` the same two forms
update and add columns. A column value follows the rule `d$c <- v` already applies today:

| Form | Each `ci` must | Each `vi` must | Result type |
|---|---|---|---|
| `d$:{...}` | be a column of `d` | be a subtype of `Vec[N, Ti]`: same length, no scalar recycling | the type of `d`, unchanged |
| `d$::{...}` | not be a column of `d` | be a `Vec[N, T]` for some `T` | `df[N]{…, ci: T}` |

`N` is the row count of `d`'s type (a literal or a `#N` index). An `Any` row count accepts any
length. The emitted R is the same `spread(d, list(...))`, which keeps the `data.frame` class
(`out[[nm]] <- v` on a data frame). The data-frame arm at `dollar_access.rs:226` (first column
only) is replaced, like the record arm at `dollar_access.rs:163` (first field only, no check).

Inside a data-frame-bound function, `d$a` is rejected today (`__RIGID_0 is not a record`,
cases/0198, against RFC-0035). That has to be fixed first for `d$:{...}` to work there.

**Mutation sugar.** `head_lang` (`parsing/mod.rs:1400`) follows `|>` and `.`; it also follows
`$:{}` and `$::{}`, so `s$:{ level = 2 }!;` and `s.normalize()$:{ level = 2 }!;` reassign `s`.
With Q2, an annotated `s` keeps its type after `s$::{ g = v }!;`.

**Emitted R.** Both forms emit the existing `spread()` helper (`configs/src/std.R`), a shallow
merge, which is already what the spread literal emits:

```r
quiet  <- spread(s, list(verbose = FALSE))
traced <- spread(s, list(trace = TRUE))
out    <- save(spread(normalize(s), list(level = 2L)))
```

Not `utils::modifyList()`: it merges nested lists recursively, so
`r$:{ db = :{ port = 1 } }` would keep `db$host` instead of replacing `db`.

**Error messages.** The suggestion repeats the literal with the other operator. The receiver is
written as in the source when it is a variable, and as `…` otherwise.

```
× Type error: Settings doesn't have a field 'trace'
   ╭─[main.ty:3:13]
 3 │ let c <- s$:{ trace = true };
   ·              ──┬──
   ·                ╰── to add a field, write `s$::{ trace = true }`
```

```
× Type error: Settings already has a field 'level'
   ╭─[main.ty:3:14]
 3 │ let c <- s$::{ level = 2 };
   ·               ──┬──
   ·                 ╰── to change a field, write `s$:{ level = 2 }`
```

The type mismatch in an update uses the existing message (`type int doesn't match type "high"`).

### Q5. Nested writes retype the whole chain

**Decision (2026-12-16): yes.**

`field_write_retype` follows the `$` chain, so after
`let a <- :{ inner = :{ x = true } }; a$inner$x <- false;`, `a` is
`list{inner: list{x: bool}}`. This finishes the note on cases/0130 in RFC-0035 ("Nested writes are
not retyped yet"). An annotated `a` keeps its declared type (Q2).

### Not reopened

- `r$g <- v` with `g` not a field stays rejected. Its message now suggests `r$::{ g = v }`.
- `r$f <- NULL` (R's field deletion) stays rejected (RFC-0035 rule table).
- The spread literal `:{ ...r, f = v }` is unchanged: it updates and adds without checking which.

### Syntax manifest

No new lexeme (`$`, `::`, `:` and `{` already exist). `typr syntax --check` should stay green; the
glossary on the site needs the new meaning of `::` after `$`.

## Verdict changes

None: no witness under `spec/witnesses/` assigns to a field, reassigns a record, or uses `$:{`.

## Gradual typing

Q1 makes an unannotated record behave like an annotated one under reassignment. Q2 is the other
side: an annotation fixes the type, its absence leaves flow typing in charge. `$:{}` and `$::{}`
work the same on both, and on `Any` they give `Any`.

## Drawbacks

- Three ways to change a field (`$<-`, `$:{}`, spread) plus one to add one (`$::{}`). The split is
  deliberate (checked vs. unchecked, statement vs. expression), but it is more to learn.
- `:{` and `::{` differ by one character, and `::` already means "access" elsewhere. The cross-
  pointing error messages are what makes this acceptable.
- Q2 needs new state in the context (the declared type of a binding) and affects every
  reassignment, records or not.
- Q3 keeps an asymmetry: `.` reads, only `$` writes. In R, `obj.field <- v` assigns a variable
  named `obj.field`, so `.` on the left was never a field write for an R user.

## Rationale and alternatives

- **One form for update and add** (the spread as an operator): a typo in a field name silently
  adds a field. Splitting makes the intent explicit, and each half checks the other's mistake.
- **A function for `|>`** (`s |> update(level = 2)`): needs a specially typed builtin with named
  arguments that are field names. `$:{}` gets the same result with syntax that already parses.
- **A `|>`-specific form** (`s |> $:{ level = 2 }`): a new parser case for the same thing.
- Doing nothing leaves `r$:{...}` type-checking and emitting invalid R.

## Prior art

- **R:** `$<-`, `[[<-`, `modifyList()`. `$<-` creates a field if it is missing and deletes it with
  `NULL`; TypR does neither, and splits `modifyList()` into update and extend.
- **TypeScript:** `obj.f = v` (checked, the declared type is kept, as in Q2) and `{ ...obj, f: v }`.
- **Rust:** `s.f = v` on a `mut` binding, `S { f: v, ..s }` for the copy; the type never changes.
- **OCaml / Elm:** `{ r with f = v }`, which only updates existing fields: TypR's `$:{}`.
- **PureScript:** the record update syntax `r { f = v }` only updates; adding a field goes through
  `Record.insert`, whose `Lacks` constraint requires the label to be absent. The same split as
  `$:{}` / `$::{}`.

## Unresolved questions

Settled on 2026-12-16 and moved out:

- Data frames are included (see Q4, "Data frames").
- `x$::{ g = v }` on a record- or data-frame-bound generic: whether the caller's extra fields are
  kept goes to `rfcs/0000-record-bound-extension.md`, for a later discussion. It does not block
  this RFC.

To settle during implementation:

1. Q1: does widening reach records nested in tuples and vectors, or only record fields?
2. Q3: is the `.` message a parse error with recovery, so that the rest of the file is still
   checked?
3. The suggestion in Q4's messages when the receiver is a long expression: `…$::{ … }`, or the
   receiver's source text?

## Future possibilities

- `[[<-` with a computed name on a record (`r[[name]] <- v`), checked against a `$T` label generic.
- A removal form (`r$-{ f }`?), now that update and extend each have their own.
- `let a: exact Pt` refusing the wider runtime value of Q2.

## Implementation checklist

- [x] `cases/`: Q1 `a <- :{ ...a, val = false }` on an unannotated record
- [x] `cases/`: Q2 annotated binding reassigned to a wider record keeps its type
- [x] `cases/`: Q3 `s.f <- v` gives the dedicated message
- [x] `cases/`: Q4 `r$:{...}` checks every field and emits `spread(r, list(...))`; `r$::{...}`
      extends; each rejects the other's case with the cross-pointing message
- [x] `cases/`: Q4 `head_lang` accepts `s$:{...}!;`
- [x] `cases/`: Q5 nested write retyped
- [x] `cases/`: data frames, `d$:{c = v}` with the length check and `d$::{c = v}` adding a column
- [x] cases/0198 fixed (column access inside a data-frame-bound function)
- [ ] `syntaxe.md` (typr.github.io), `docs/reference/records.md` (remove the "Current limits",
      document `$:{}`/`$::{}`), `scripts/syntax-glossary.mjs` (`::`)
- [ ] `Implemented in:` filled in above
