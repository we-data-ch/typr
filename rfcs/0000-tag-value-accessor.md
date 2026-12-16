- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-15

# Reading a tag's value: the `$value` accessor

## Summary

A tag's payload gets a read-only accessor, `$value` (or `.value`). On a single tag,
`.Personne("Pierre")$value` has type `char`. On a union of tags in which every variant carries a
value, `$value` has the union of the payload types. If the union contains a bare tag (`.None`),
or any member that is not a tag, the accessor is refused with a dedicated error. To make
`$value` the R you would write by hand, the key under which the emitted R stores the payload is
renamed from `body` to `value`.

## Motivation

Today the only typed way to read the payload of a tag is `match`:

```typr
let pierre <- .Personne("Pierre");
let nom <- match pierre { .Personne(n) => n };
```

The forms an R user tries first are both refused:

```typr
print(pierre$body);
```

```
  × .Personne("Pierre") has no field 'body'
  help: `$` reads a field of a record (`list { ... }`), a module or a data
        frame.
```

```typr
print(pierre.body);
```

```
  × Type error: This expression doesn't type-check
   ·       ─────┬─────
   ·            ╰── Unexpected expression here
```

The second message does not say what is wrong. Yet the payload is right there in the emitted R:
a tag literal compiles to `structure(list('Personne', body = "Pierre"), class = c('Personne',
'Tag', 'list'))`, and `match` reads it back with `pierre[["body"]]`. For a single tag, the
`match` has one arm and cannot fail. For a union whose arms all just return the payload
(`match t { .Celsius(c) => c, .Fahrenheit(f) => f }`), the `match` restates the type and does no
real work.

The name `body` also reads badly to an R user. In R, `body(f)` is the body of a *function*.

## Guide-level explanation

A tag carries at most one value. You read it with `$value`:

```typr
let pierre <- .Personne("Pierre");
let nom: char <- pierre$value;           # "Pierre"

let p <- .Point(:{x: 1, y: 2});
let x: int <- p$value$x;                 # the value is a record: read its field as usual
```

`.value` is accepted wherever `$value` is, the same way `.field` and `$field` are on a record.

On a union, `$value` works as long as **every** variant carries a value. Its type is the union
of their types:

```typr
let t: .Celsius(num) | .Fahrenheit(num) <- .Celsius(21.5);
let degres: num <- t$value;              # every variant carries a num

let u: .Id(int) | .Nom(char) <- .Id(7);
let cle: int | char <- u$value;          # an int or a char: you know which only through `match`
```

When a variant carries nothing, `$value` would have nothing to return, so it is refused:

```typr
let o: .Some(int) | .None <- .Some(3);
let v <- o$value;                        # error T069: `.None` carries no value
let v <- match o { .Some(n) => n, .None => 0 };   # what you write instead
```

`$value` only reads. `pierre$value <- "Paul"` is refused: build a new tag, `.Personne("Paul")`.

**For an R user:** a tag is a list whose first element is its name and whose `value` element is
its payload. `pierre$value` is the R you would write. The difference is that TypR only lets you
write it once it has proved that `value` is there, and it tells you its type.

## Reference-level explanation

### Syntax

No new syntax and no new lexeme. `e$value` and `e.value` are the existing `Op::Dollar` and
`Op::Dot` field-access forms, with the field name `value`. The syntax manifest does not change.

`value` is not reserved. It takes this meaning only when the receiver's type is a tag or a
union of tags. On a record, `r$value` still reads a field named `value`.

### Typing rule

Let `e : T`, reduced through aliases (`T.reduce(context)`). Flatten `T` into its union members
`M1 | … | Mn` (`n = 1` for a type that is not a union).

1. If every `Mi` is `Type::Tag(name_i, inner_i, _)` with `inner_i` not `Empty`, then
   `e$value : inner_1 | … | inner_n`, normalized like any other union. Duplicate members collapse,
   so `.Celsius(num) | .Fahrenheit(num)` gives `num`. Generic payloads are instantiated as usual:
   on `.Ok(T) | .Err(E)`, the accessor has type `T | E`.
2. If at least one `Mi` is a bare tag (`Type::Tag(_, Empty, _)`), refused with **T069**. The
   message names every bare variant.
3. If `T` is a union that mixes tags with members that are not tags (`.Aa(int) | char`), also
   refused with **T069**, naming the non-tag members. The accessor is defined on tags, and an
   `int` has no `value`.
4. If no member is a tag, the current behaviour is unchanged: record field, module member, data
   frame column, or `T050`.

**Soundness.** Under rule 1, `e$value` means exactly the exhaustive match
`match e { .V1(x) => x, …, .Vn(x) => x }`, which the type checker already accepts today with
that same type. Every runtime value of type `T` has a `value` element, so `e[["value"]]` cannot
return `NULL`. The accessor adds no runtime case that `match` did not already cover.

The check belongs in `field_access`, shared by `dollar_access.rs` and `dot_pipe_access.rs`, so
both spellings follow one rule. On `Op::Dot`, the method-call sugar (`e.f(args)`) and `e.c(...)`
are resolved first, as today. `pierre.value(x)` therefore stays a call to `value(pierre, x)`.

As an assignment target (`e$value <- v`, `e.value <- v`), the accessor is refused with **T070**,
at type checking.

### Representation: `body` becomes `value`

The payload key of the emitted R changes from `body` to `value`, so that the accessor and the R
are the same word:

| Where | Today | After |
|---|---|---|
| Tag literal (`to_r_tag`) | `list('V', body = x)` | `list('V', value = x)` |
| Variant constructor (`tag_variant_pipeline`) | `list("V", body = x)` | `list("V", value = x)` |
| `match` binding (`pattern_to_condition`) | `n <- e[["body"]]` | `n <- e[["value"]]` |
| Variant validators (`tag_body_validation`) | read `body` | read `value` |
| Standard library `std.R` (`unwrap`, `expect`, `unwrap_or`, `to_native.Some`, `to_nullable.Option`) | `value$body`, `x$body` | `value$value`, `x$value` |

`std.R` exists in two copies (`crates/typr-cli/configs/src/std.R`, `crates/typr-mcp/data/std.R`),
and both change. The transpiler tests that check `body =` change with them.

This is a change to the R emitted for code that already compiles. Plain R code that reads a
TypR tag by hand with `$body` or `[["body"]]` breaks. That is the main cost of this RFC (see
*Drawbacks*).

### Interaction with what already exists

- **`match`:** unchanged. It stays the only way to know *which* variant you have. The accessor
  loses that information, by design.
- **Variant constructors:** a value built by `Personne(...)` and the literal `.Personne(...)`
  have the same representation, so the accessor reads both.
- **Records:** a record payload chains (`p$value$x`).
- **Standard library:** `Option` is `.Some(T) | .None`, so `$value` on an `Option` is refused
  (T069), and `unwrap`/`unwrap_or` stay the right tools.
- **`Any`:** see *Gradual typing*.

### Emitted R

```typr
let nom <- pierre$value;
let x <- p$value$x;
let degres <- t$value;
```

```r
nom <- pierre[["value"]]
x <- p[["value"]]$x
degres <- t[["value"]]
```

`[[` and not `$`, because `$` on an R list does partial matching, and because `[[` is what `match`
emits. Both paths produce the same text. No helper and no runtime are added.

### Error messages

The human-readable output does not print codes. The messages below are what `typr check`
shows, and the codes appear wherever codes are reported. New codes: **T069** `TagWithoutValue` and **T070** `TagValueReadOnly`. The numbers are
provisional: `develop` stops at `T066`, the `project-contracts` branch takes `T067`–`T068`, and
the final numbers are those free at implementation time. Each goes into `CODES` in
`typr_error.rs`, with its explanation.

On a bare tag:

```
  × `.None` carries no value
   ╭─[main.ty:2:11]
 2 │ let v <- n$value;
   ·            ──┬──
   ·              ╰── `.None` is a bare tag
   ╰────
  help: a bare tag has nothing to read; test it with `match` instead
```

On a union containing bare tags:

```
  × not every variant of (.Some(int) | .None) carries a value
   ╭─[main.ty:2:11]
 2 │ let v <- o$value;
   ·            ──┬──
   ·              ╰── `.None` carries no value
   ╰────
  help: match o { .Some(n) => n, .None => ... }
```

On a union mixing tags with other types:

```
  × `$value` reads a tag, and (.Aa(int) | char) is not only tags
   ╭─[main.ty:2:11]
 2 │ let v <- m$value;
   ·            ──┬──
   ·              ╰── `char` is not a tag
   ╰────
  help: match m { .Aa(n) => ..., c as char => ... }
```

As an assignment target:

```
  × the value of a tag is read-only
   ╭─[main.ty:2:1]
 2 │ pierre$value <- "Paul";
   · ──────┬─────
   ·       ╰── build a new tag instead: .Personne("Paul")
   ╰────
```

`pierre.value` on a receiver that is neither a tag nor a record no longer goes to the catch-all
"Unexpected expression here": it gets the `T050` message that `$` already gives.

## Verdict changes

No existing witness changes verdict: the witnesses of decisions `0037` and `0046` concern
neither tags nor field access. The representation change touches no witness, because witnesses
check verdicts, not the emitted R.

New witnesses, to be moved into `spec/witnesses/` at gate 1:

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let pierre <- .Personne("Pierre");
let nom: char <- pierre$value;
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let pierre <- .Personne("Pierre");
let nom: char <- pierre.value;
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let p <- .Point(:{x: 1, y: 2});
let x: int <- p$value$x;
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let t: .Celsius(num) | .Fahrenheit(num) <- .Celsius(21.5);
let degres: num <- t$value;
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let u: .Id(int) | .Nom(char) <- .Id(7);
let cle: int | char <- u$value;
```

```typr
#@witness RFC-0000
#@expect rejects T069
#@pending RFC-0000
let o: .Some(int) | .None <- .Some(3);
let v <- o$value;
```

```typr
#@witness RFC-0000
#@expect rejects T069
#@pending RFC-0000
let n <- .None;
let v <- n$value;
```

```typr
#@witness RFC-0000
#@expect rejects T070
#@pending RFC-0000
let pierre <- .Personne("Pierre");
pierre$value <- "Paul";
```

The exhaustive `match` form with the union type, which justifies rule 1, already compiles today
(`let z: int | char <- match u { .Aa(a) => a, .Bb(b) => b };`).

## Gradual typing

Unannotated code: `let pierre <- .Personne("Pierre")` infers `.Personne(char)`, so
`pierre$value` works with no annotation. That is the common case.

A value typed `Any` stays opaque. `x$value` on `x: Any` is refused today (`any has no field
'value'`) and still is. That is consistent with every other `$` on `Any`. Opening `$` on `Any`
would be a general question, not one specific to tags.

## Drawbacks

- **Breaks plain R that reads a tag by hand.** Renaming `body` to `value` changes the emitted
  R. An R package that consumes TypR values and reads `$body` must update. This is the cost of
  having the accessor and the R be the same word. Keeping `body` in R behind a `$value`
  accessor would avoid the break, but the TypR code would then no longer read like its R
  output.
- **The union rule loses which variant you had.** On `.Ok(char) | .Err(char)`, `r$value` has type
  `char` whether it is a result or an error message. The type checker cannot catch confusing
  the two, because both arms collapse into one type. This is the strongest argument against
  rule 1. The alternative is to accept unions only when the payload types are identical, which
  is exactly the case where the problem is worst. Only `match` protects against it, and the
  documentation should say so.
- **A second way to do what `match` does.** The two coexist. A reader can wonder why `$value`
  works on one union and not on another, and the T069 message has to carry the explanation.
- **A refusal that depends on the type.** Adding a bare variant to a union (`| .Inconnu`) makes
  every `$value` on it fail. That is the point (the compiler is protecting you), but it
  surprises if you do not expect it.

## Rationale and alternatives

- **Do nothing.** `match` works. The cost is boilerplate in the common cases and a confusing
  message for `pierre.body`.
- **Name `body`** (the current R key). It avoids the representation change, but in R `body()`
  belongs to functions. **`payload`** is not R vocabulary. **`value`** is the word R already uses
  for "the thing being carried or assigned" (`names(x) <- value`, `FUN.VALUE`, `on.exit`/`tryCatch`
  handlers), and reads naturally in `pierre$value`.
- **Accessor only on a single tag.** Simpler, but it refuses `.Celsius(num) | .Fahrenheit(num)`,
  where the access is obviously meaningful.
- **Accessor only when all payloads have the same type.** Sound, but the rule is harder to
  explain than "every variant has a value", and it gives up the `int | char` case, which is
  just as sound.
- **Reuse `T050`.** That was the first draft. A dedicated code tells the user that the
  receiver *is* a tag and what is missing, which "has no field" does not.
- **Destructuring in `let`: `let .Personne(n) <- pierre;`.** It complements the accessor
  rather than replacing it, because a statement cannot be chained (see *Future possibilities*).

## Prior art

- **R:** S3 objects built with `structure(list(...), class = ...)` are read with `$` or `[[`. That
  is what the emitted code does. `$value` is the R an R user would write.
- **TypeScript:** reading a property common to every member of a union is allowed, and its type
  is the union of the property types. A property missing from one member is refused. That is
  rule 1 and rule 2, almost word for word.
- **Rust:** no access to an enum's payload without a pattern, but a tuple struct is read with
  `.0`. A tag outside any union plays that role.
- **Haskell:** record accessors on a type with several constructors are *partial* and fail at
  runtime when the constructor does not have the field. That is a widely regretted feature,
  and rule 2 is there to prevent it.

## Unresolved questions

To settle before merge:

1. **The `.Ok(char) | .Err(char)` case** (second drawback): accept it as is, or emit a warning
   when the union collapses several variants into one payload type.

During implementation:

2. The final numbers of T069/T070, depending on what `develop` holds at that point.
3. Whether a compatibility period is needed for `body`, for example a `$body` in the generated
   validators that still accepts old values. This matters only for TypR values serialized
   before the change (`saveRDS`).

## Future possibilities

- `let .Personne(n) <- pierre;`: irrefutable destructuring, accepted on a single tag, as the
  counterpart to `let :{a, b} <- t;`.
- Flow narrowing (`if (o is .Some) o$value`), which would make the accessor usable on
  `.Some(int) | .None` after a test. That is a separate RFC.

## Implementation checklist

- [x] Target cases written, status `open` until implemented:
      `cases/0192-tag-value-accessor/` (`$value`, `.value`, record chain, union with one payload
      type and with several, emitted `value =` / `[["value"]]`) and
      `cases/0193-tag-value-accessor-rejections/` (T069 three ways, T070). Freeze both once green.
- [ ] Representation renamed: transpiler, validators, both copies of `std.R`, transpiler tests
- [ ] T069/T070 added to `CODES` (`typr_error.rs`) with their explanations
- [ ] No lexeme changes: `typr syntax --check` stays green
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
