- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2027-01-02

# Missing-value suffixes: `T?`, `T~` and `T~?`

## Summary

Add two postfix type suffixes: `T?` is a concise spelling of `T | null`, and
`T~` a concise spelling of `T | na`. They combine as `T~?`, which is
`T | na | null`. TypR already provides `[T]` for an arbitrary-length array;
this RFC also clarifies when to prefer it over the more explicit
symbolic-length form `[#N, T]`.

## Motivation

R has two distinct notions of a missing value. `null` is the absence of a
value; `na` is a value that exists in the data but is unknown. Signatures that
accept either one currently repeat the longer union form:

```typr
let first <- fn(xs: [#N, num | na]): num | na { xs[[1]] };
let find <- fn(id: int): Box | null { lookup(id) };
```

The suffixes make the intent easier to see and keep nested signatures readable:

```typr
let first <- fn(xs: [#N, num~]): num~ { xs[[1]] };
let find <- fn(id: int): Box? { lookup(id) };
```

For an array whose length is arbitrary, the existing concise form is preferred:

```typr
let first <- fn(xs: [num~]): num~ { xs[[1]] };
```

## Guide-level explanation

| Suffix | Same type as | Meaning |
|---|---|---|
| `T?` | `T \| null` | the value may be absent |
| `T~` | `T \| na` | the data may have holes |
| `T~?` | `T \| na \| null` | both |

The suffixes work wherever a type does, including inside arrays, records and
function types. `[T]` means an array of `T` with an unknown length. `[#N, T]`
instead names a symbolic length that can participate in type relationships and
arithmetic; the two forms are intentionally not interchangeable.

```typr
type MaybeBox <- Box?;
let read <- fn(x: num~): num~ { x };
let values <- fn(xs: [#N, num~]): [#N, num~] { xs };
```

The position of a suffix matters: `[num~]?` is an array with holes that may
itself be absent, while `[num?]` is an array whose elements may be `null`.

The suffixes do not change the existing requirement that code handling a
possibly missing value must obey the rules for the corresponding union.

## Reference-level explanation

### Syntax

After any single type expression, an optional `~` followed by an optional `?`
expands to a union:

```text
T?       == T | null
T~       == T | na
T~?      == T | na | null
[N, T~]  == [N, (T | na)]
```

`T~?` is the only accepted order, and a suffix cannot be repeated: `T?~`, `T??`
and `T~~` are syntax errors. As elsewhere in types, whitespace before a suffix
is accepted and ignored.

The suffixes may be used wherever a type is accepted, including aliases,
generics, records and function return types. Existing `name?: T` optional
function parameters remain unchanged: that `?` belongs to the parameter label,
not to its type.

The syntax manifest gains `?` and `~` as operator symbols. The canonical pretty
printer may continue to print expanded forms.

### Typing rules

Parsing a suffixed type produces exactly the same internal type as parsing its
expanded union. Subtyping, unification, overload selection, narrowing and
missing-value validation therefore remain unchanged.

### Interaction with existing syntax

The postfix suffixes have precedence over infix union operators, so `T~ | U` is
`(T | na) | U`. Parentheses remain available for the opposite grouping.
Kinded generic sigils such as `?B` continue to parse as kinded generics; the
postfix form starts after a complete type. `~` is reserved as a future *prefix*
sigil, which the postfix form does not prevent for the same reason.

### Emitted R

Unchanged. Because the parser expands the suffixes before type checking, code
using them emits exactly the same R as the corresponding union source.

### Error messages

There is no new typing error. A standalone `?` or `~` remains invalid as a
type, and all existing diagnostics for malformed or unsupported types continue
to apply.

## Verdict changes

No existing witness changes verdict; this RFC adds only alternative spellings
for existing types.

## Gradual typing

Unannotated code is unaffected. The suffixes are useful only where a type is
written, and they do not make inferred values more or less permissive.

## Drawbacks

There are two more spellings to teach and document, and `~` has no precedent as
a missing-value marker. Printing the canonical union form can also surprise
users who expect the shorthand to round-trip textually.

`T?` makes nullable record fields more tempting, while a field holding `null`
is currently dropped by its record constructor (case 0321). That bug should be
fixed in the same release.

## Rationale and alternatives

- **`T?` for `T | na`.** The first draft of this RFC. It contradicts what `T?`
  means in other languages and leaves `null` without a short form.
- **`T!` for `T | na`.** Rejected: other languages use `!` for nearly the
  opposite, a value asserted to be present.
- **One suffix for both.** Rejected: `na` and `null` have different runtime
  representations. `[int | na]` is emitted as an atomic vector, `[int | null]`
  as a `typed_vec`.
- **Making `T` implicitly include `na`.** This would conflict with the accepted
  rule that missing values must be declared explicitly.
- **Keeping only the unions.** This leaves common signatures unnecessarily
  verbose, `T | na` above all.

## Prior art

Kotlin, Swift, C# and Dart use `T?` for a nullable or optional type. TypR gives
it the same meaning, mapped to its existing `null` union rather than to a
runtime `Option` container. Those languages have no counterpart to R's `na`,
hence a separate marker.

## Unresolved questions

None for the syntax and typing semantics proposed here.

## Future possibilities

The shorthands could later be used consistently in generated signature displays
or documentation, but canonical compiler output is out of scope for this RFC.

## Implementation checklist

- [x] `cases/0361-optional-type-suffix/` covering the new behaviour
- [x] `typr syntax --write` if a lexeme changed (grammars are generated)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
