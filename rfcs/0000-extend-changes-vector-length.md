- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-15

# Make `extend` change the vector length in its type

## Summary

`extend(v, x)` appends one element at runtime but promises that the vector keeps
the same length and the same representation in its type. This RFC makes the type
follow the operation: `extend` becomes a typed primitive whose result is one
element longer than its input, of the same element type and the same vector kind
(native `Vec` or TypR array). The mutation sugar `v |> extend(x)!` stops being
accepted; appending produces a new binding, as `c(v, [x])` already does.

## Motivation

The stdlib declares `extend` twice, identically, in
`std.ty:113-120` and `crates/typr-cli/configs/std/std_R.ty:113-120`:

```
@extend: ([#N, T], T) -> [#N, T];
```

The R implementation (`crates/typr-cli/configs/src/std.R:650-664`) and the Rust
implementation (`rust_backend/mod.rs:1212-1215`, `rust_backend/runtime.rs:288-292`)
both append the element. The declared length is therefore wrong.

```typr
let a <- [1, 2, 3];
let b <- extend(a, 4);
```

`typr debug -y` reports `expr 1 type: [3, int]` and `expr 2 type: [3, int]`,
although `b` has four elements at runtime. An honest annotation is rejected:

```typr
let b: [4, int] <- extend(a, 4);
// T001: Type mismatch: expected [4, int], got [3, int]
```

Three related surprises come from the same mistake:

1. **The representation changes silently.** With a native vector,
   `let v <- c(1, 2, 3); let w <- extend(v, 4);` infers `Vec[3, int]` for `v`
   and `[3, int]` for `w`: a native `Vec` becomes an array type even though the
   emitted R calls `extend.default`, which is `c(vec, x)`. Running that R drops
   the `Integer` / `typed_dim` attributes of the input.
2. **The mutation sugar works only because the type lies.**
   `let a <- [1, 2, 3]; a |> extend(4)!;` compiles, while
   `a |> c([4])!;` is rejected with T001 (`[3, int]` vs `Vec[4, int]`). On a
   native vector, `v |> extend(4)!;` even retypes `v` from `Vec[3, int]` to
   `[3, int]`. The sugar is unsound: the binding claims a length it no longer
   has.
3. **Users cannot correct the signature locally.** A declaration such as
   `@extend: ([#N, int], int) -> [#N + 1, int];` is accepted syntactically but
   ignored for the preloaded primitive (`typr debug -y` shows `UnknownFunction`
   for the declaration and still infers `[3, int]`). The same is true of a local
   `@c`, so there is no workaround at the call site.

`append` has the same lie in `crates/typr-cli/configs/std/base.ty:901-909`
(`-> [#N, T]` for an insertion) and additionally infers `any` in practice;
it is listed as an unresolved question below, not changed by this RFC.

Relevant ledger state: decision 0048 ("`c` concatenates same-type values…") is
`proposed`, not accepted, and its text says the implementation is not done while
case 0174 is already `fixed`. Nothing accepted constrains this proposal.

## Guide-level explanation

After this RFC, `extend` is TypR's append. It does not change its input; it
returns a new vector whose length is one greater, and the type shows it:

```typr
let a <- [1, 2, 3];                 // [3, int]
let b <- extend(a, 4);              // [4, int]
let c: [4, int] <- extend(a, 4);    // accepted

let v <- c(1, 2, 3);                // Vec[3, int]
let w <- extend(v, 4);              // Vec[4, int]
```

Someone coming from R should read `extend(v, x)` as R's `append(v, x)`, except
that the result must be bound to a new name. R's `c(v, 4)` remains a
concatenation of same-type values: in TypR the scalar still needs wrapping,
`c(v, [4])`, and that expression keeps producing a native `Vec` even when its
argument is a TypR array. `extend` preserves the kind of its first argument.

Appending repeatedly is written as new bindings:

```typr
let a <- [1, 2, 3];
let b <- extend(a, 4);
let d <- extend(b, 5);              // [5, int]
```

The old `a |> extend(4)!;` form is rejected after this change. Its replacement
is `let b <- extend(a, 4);`.

## Reference-level explanation

### Syntax

No lexeme changes. `extend(v, x)` stays an ordinary call expression; the syntax
manifest (`crates/typr-core/src/components/syntax/mod.rs`) is untouched.

### Typing rules

`extend` is resolved by a dedicated rule in `processes/type_checking`, in the
same style as `typing_vector` (`mod.rs:1010-1132`):

```
Γ ⊢ v : Kind[N, T]    Kind ∈ { native Vec, TypR array }
Γ ⊢ x : T
────────────────────────────────────
Γ ⊢ extend(v, x) : Kind[N + 1, T]
```

- The kind of the result is the kind of `v`: native `Vec` in, native `Vec` out;
  array in, array out.
- `N + 1` is computed with the existing `vec_index_sum` helper. A concrete
  length yields a concrete literal (`[4, int]`, `Vec[4, int]`); a symbolic
  length yields the existing `Type::Operator(Addition, …)` node, which already
  unifies with a concrete annotation (`[#N + 1, int]` is accepted syntax and
  `[3 + 1, int]` unifies with `[4, int]`).
- The element type is `T` exactly. No coercion and no lifting: `extend(a, [4])`
  and `extend(a, 4.5)` on `[3, int]` remain errors, with the same T042 diagnostic
  as today.
- A local `@extend` declaration does not override the primitive, as for `c`.
  The stdlib entries in `std.ty`, `configs/std/std_R.ty` and
  `crates/typr-mcp/data/stdlib.md` are updated to the new rule (or removed from
  the signature catalogue if primitives are documented separately); the two
  copies must not drift.

### Interaction with what already exists

- `c(...)` keeps its own rule: same-type vector concatenation, with the
  resulting length computed by `vec_index_sum`, and always a native `Vec`
  result. `extend` and `c(v, [x])` agree on length and element type; they do not
  agree on container kind, and that difference stays documented.
- The `!` sugar (`processes/transpiling`, mutation of a binding) checks the
  assigned value against the binding's existing type. Because the result of
  `extend` is now one longer, `v |> extend(x)!;` fails with T001 instead of
  silently succeeding. It must not be special-cased for `extend`.
- No changes to generics, tags, records, interfaces, modules, or the raw-R
  escape hatch. Decision 0048 stays `proposed`; this RFC does not depend on its
  scalar-lifting extension of `c`.

### Emitted R

Unchanged for both examples:

```r
`a` <- c(1L |> as.Integer(), 2L |> as.Integer(), 3L |> as.Integer()) |> identity()
`b` <- extend(a, 4L |> as.Integer())
```

```r
`v` <- c(1L |> as.Integer(), 2L |> as.Integer(), 3L |> as.Integer())
`w` <- extend(v, 4L |> as.Integer())
```

The `vec_extend` alias emitted in untyped-function contexts
(`transpiling/mod.rs:1596-1597`) stays as it is. The Rust target already
appends (`typr_rt::extend`), so it needs no runtime change. The differential
case 0120 (R and Rust agree on `extend`) stays valid.

### Error messages

Misuse after the change:

```typr
let a <- [1, 2, 3];
let b <- extend(a, [4]);
// T042: No signature of 'extend' matches this call with ([3, int], [1, int]);
//       available: ([#N, T], T) -> [N+1, T]
```

```typr
let a <- [1, 2, 3];
a |> extend(4)!;
// T001: Type mismatch: expected [3, int], got [4, int]
```

## Verdict changes

No existing witness changes verdict: the four witnesses in `spec/witnesses/`
cover decision 0037 and a malformed 0046 witness, none covers `extend`. Nothing
in `spec/` is edited by this RFC. The malformed `0046/stdlib-r-interop` witness
is an unverified concern, left untouched.

New witnesses, all `PENDING` today (checked with `typr witness`):

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let a <- [1, 2, 3];
let b: [4, int] <- extend(a, 4);
```

```typr
#@witness RFC-0000
#@expect rejects T001
#@pending RFC-0000
let a <- [1, 2, 3];
a |> extend(4)!;
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let v <- c(1, 2, 3);
let w: Vec[4, int] <- extend(v, 4);
```

## Gradual typing

Annotations are not required: unannotated `extend(a, 4)` is inferred as
`[4, int]` instead of `[3, int]`. The change is therefore visible in inference,
not only in explicitly annotated code. Arguments of type `Any` keep following
the existing gradual rules; this RFC adds no coercion and no new `Any` behaviour
and does not rely on the `proposed` decision 0049.

## Drawbacks

- It is a breaking change: every `x |> extend(v)!;` in existing code must become
  a new binding. The current sugar is unsound, but code may depend on it.
- `extend` becomes another special-cased primitive in the type checker, next to
  `c`. The two rules must stay consistent on length arithmetic.
- The result kind is preserved while `c` always returns a native `Vec`; the two
  append idioms remain slightly different to teach.
- `append` stays inconsistent (wrong declared length, `any` inference) until a
  separate change.
- The ledger already shows 14 RFCs in flight against a stated limit of 2;
  adding one has a coordination cost.

## Rationale and alternatives

1. **Only fix the signature to `([#N, T], T) -> [#N + 1, T]`.** The smallest
   change, but a native `Vec` would still be typed as an array after `extend`,
   and the mutation sugar would keep working with a length that changes. It
   fixes the error message, not the unsoundness.
2. **Keep the current signature and fix the docs.** Honest prose cannot make a
   type true; `let b: [4, int] <- extend(a, 4);` would still be rejected.
3. **Remove `extend` and tell everyone to use `c(v, [x])`.** Simpler in the
   checker and already correctly typed, but it removes a name that mirrors R's
   `append`, changes emitted R for existing code, and would need a migration
   path for the Rust target and case 0120.
4. **This proposal.** Keep the runtime and the emitted R, make the type mean
   what the runtime does, and accept the migration cost on `!`. The cost is
   paid once by the few programs that mutate with `extend`; the benefit is that
   length and kind stop being lies in every other program.

Doing nothing leaves a stdlib function whose declared type is false, and a
mutation sugar that silently retypes a binding.

## Prior art

R's `append(x, values, after)` and `c(x, values)` append without mutating `x`;
R's length is dynamic and never part of the type. Python's `list.append`,
Rust's `Vec::push` and Julia's `push!` mutate in place, but their type does not
carry the length. Functional `cons` returns a new, one-longer structure, which
is closer to TypR's immutable bindings. TypR already computes vector lengths in
`c`; this RFC applies the same idea to the single-element case.

## Unresolved questions

- Should `append` be corrected to `[#N + #M, T]` and given a working return
  type in this RFC, or in `rfcs/0000-stdlib-base-r-interop-signatures.md`,
  which already tracks inaccurate `base`/`utils` signatures? Its declared
  `-> [#N, T]` is the same class of error.
- Should `c` also preserve the array kind of its arguments? It currently
  returns a native `Vec` for two arrays. That is a separate decision, not a
  prerequisite here.
- Should there be a deprecation window where `v |> extend(x)!;` warns (for
  example T058-T062) before becoming an error, or is a clean break preferable
  in the next release?
- The two stdlib signature copies (`std.ty` and `configs/std/std_R.ty`) and
  `crates/typr-mcp/data/stdlib.md` must be updated together; whether primitives
  should be removed from the `@` catalogue entirely is an internal decision to
  record with `typr decision add`, not part of this RFC.

## Future possibilities

- A length-changing update syntax (`v[i] <- x`, `[<-`) could make growth
  explicit instead of relying on a mutation sugar.
- Reusing the length arithmetic for `head` / `tail` and other length-generic
  stdlib functions.
- Converting between TypR arrays and native R vectors explicitly (`as_vec`
  exists, `to_vec` in the blog does not), once representation changes can be
  expressed in a type.

## Implementation checklist

- [ ] `cases/NNNN-slug/` covering the new behaviour
- [ ] `typr syntax --write` if a lexeme changed (grammars are generated)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
