- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet released
- **Start date:** 2026-12-31

# Primitive `int` implements `Eq`/`Ord`, and `max`/`min` are `Ord`-constrained

## Summary

`int` implements the standard library's `Eq` and `Ord` interfaces via free functions `eq` and
`compare`. `max` and `min` move from doc-only `num`-specific entries to typed T1 signatures
constrained by `Ord`:

```typr
@max: (a: [#N, Ord@A]) -> Ord@A;
@min: (a: [#N, Ord@A]) -> Ord@A;
```

So `max(xs)` works on `[int]` — and on any vector whose element type provides `compare` —
because `int` satisfies `Ord`, not because of a special-case numeric overload. A compiler fix
makes `Type::to_interface` keep concrete return types when deriving a type's natural interface,
which is what allows a primitive whose `compare` returns `int` to satisfy
`compare: (Self, Self) -> int`.

The first implementation is deliberately limited to `int`. It does not add `Eq` or `Ord`
instances for `num`, `char`, or `bool`, and it does not change numeric promotion.

## Motivation

Today a TypR user cannot call `max` on a vector of integers:

```typr
let xs: [int] <- [3, 1, 2];
max(xs);
```

```
Type error: Function max<[any, int]> not defined in this scope.
```

There are four independent reasons:

1. `max` is declared only in `crates/typr-cli/configs/std/base.ty`, a doc-only (T2) source that
   feeds the documentation/MCP but never `.std_r_typed.bin` (`R_DOC_ONLY_SOURCES` in
   `crates/typr-cli/src/standard_library.rs`). Decision 0015 fixes T2 as doc-only.
2. That doc-only signature is `@max: (x: [#N, num]) -> num;`, and `int` is not a subtype of
   `num` in TypR. Even declaring it locally rejects `[int]`:
   `No signature of function 'max' matches this call. Called with 1 argument(s): ([any, int])`.
3. `crates/typr-cli/configs/std/ord.ty` already defines
   `type Eq <- interface { eq: (Self, Self) -> bool };` and
   `type Ord <- interface { compare: (Self, Self) -> int };`, but no primitive provides `eq` or
   `compare`, so `int` cannot satisfy either interface.
4. `Type::to_interface` (`crates/typr-core/src/components/type/mod.rs`) replaces the receiver
   type with `Self` in **every** position of a function signature, including the return type.
   With `@compare: (int, int) -> int`, the derived natural interface method becomes
   `compare: (Self, Self) -> Self`; `signatures_compatible` then requires `Self <: int`, which
   fails. The same bug affects `eq: (bool, bool) -> bool` on `bool`: the return type happens to be
   the receiver type. A named alias hides it (`type MyInt <- int;` with
   `compare: (MyInt, MyInt) -> int` satisfies `Ord`), which is why user-defined records work while
   primitives do not.

Finally, `ord.ty` still writes `@unique: (a: [#N, Eq]) -> [#N, Eq];` and
`@sort: (a: [#N, Ord]) -> [#N, Ord];` with bare interfaces. That older path
(`try_interface_subtype_match` in `function_application.rs`) does not infer the caller's element
type through the array: `sort([Point])` fails even when `Point` provides `compare`. RFC 0034's
`Interface@Id` syntax (`[#N, Ord@A] -> Ord@A`) does infer it and is already implemented.

## Guide-level explanation

`Eq` and `Ord` are structural interfaces: a type satisfies them by providing free functions whose
first parameter is that type. No `impl` block, no explicit annotation on `int`. For integers the
standard library provides:

```typr
@eq: (int, int) -> bool;
@compare: (int, int) -> int;   # negative if a < b, 0 if equal, positive if a > b
```

`max`, `min`, `sort` and `unique` are then ordinary `Ord`/`Eq`-constrained functions. To teach an R
user: "`max` and `min` work on any vector whose elements can be compared; integers can be compared out of
the box, and your own types opt in by writing a `compare` function."

```typr
let xs: [int] <- [3, 1, 2];
let hi: int <- max(xs);        # 3
let lo: int <- min(xs);        # 1
let ordered: [int] <- sort(xs);# [1, 2, 3]

type Point <- list { x: int };
let compare <- fn(a: Point, b: Point): int {
  if (a.x < b.x) { 0 - 1 } else { if (a.x > b.x) { 1 } else { 0 } }
};
let ps: [Point] <- [Point:{x=1}, Point:{x=3}];
let biggest: Point <- max(ps); # Point{x=3}
```

`Eq`, `Ord`, `eq`, `compare`, `max` and `min` are part of the typed standard library (T1), so no
file import is needed. A vector whose element type does not provide `compare` is rejected at type
checking time, with the declared `Ord`-constrained signatures shown in the help.

## Reference-level explanation

### Scope

This RFC makes the following public contract available in the typed standard library:

- `int` satisfies `Eq` and `Ord` through `eq(int, int) -> bool` and
  `compare(int, int) -> int`.
- `unique` and `sort` preserve the caller's element type through `Eq@A` and `Ord@A`.
- `max` and `min` each accept one vector whose elements satisfy `Ord` and return an element
  with that same concrete type.

Variadic R forms such as `max(x, y, ...)` are not part of this contract. The first release
supports non-empty vectors; an empty vector remains a runtime error, as it has no element to
return.

### Syntax

No new syntax and no change to `crates/typr-core/src/components/syntax/mod.rs`. This RFC uses the
existing `type I <- interface { ... }` declaration and the `Interface@Id` bound syntax from
RFC 0034 (`Type::Bounded`).

### Typing rules

1. **Natural interface derivation** (`Type::to_interface`,
   `crates/typr-core/src/components/type/mod.rs`). For a concrete type `T` and a declared method
   `m: (T, ...) -> R`, the derived method signature replaces `T` by `Self` in **parameter types
   only**; the return type remains `R`. Both callers of this derivation
   (`interface_methods_satisfy` in `is_subtype_raw` and `check_interface_satisfaction` in
   `interface_satisfaction.rs`) share the change. Variance in `signatures_compatible` is unchanged:
   parameters are contravariant, return is covariant. An interface requiring `-> Self` is still
   satisfied by a candidate returning `T`, because `T <: Self` holds when `Self` is the target
   generic; an interface requiring `-> int` is now satisfied by a candidate on `int` returning
   `int`.
2. **Primitive `Eq`/`Ord` instances**. Two T1 signatures in `crates/typr-cli/configs/std/ord.ty`:
   `@eq: (int, int) -> bool;` and `@compare: (int, int) -> int;`. Because their first parameter
   is `int`, `int.to_interface(context)` contains `eq: (Self, Self) -> bool` and
   `compare: (Self, Self) -> int`, so `int <: Eq` and `int <: Ord`. No subtyping rule is added to
   `is_subtype_raw` for primitives, and `int` remains **not** a subtype of `num`.
3. **Interface-bound vector signatures**. `ord.ty` migrates `unique`/`sort` to explicit RFC 0034
   bound ids and adds `max`/`min`:
   ```typr
   @unique: (a: [#N, Eq@A])  -> [#N, Eq@A];
   @sort:   (a: [#N, Ord@A]) -> [#N, Ord@A];
   @max:    (a: [#N, Ord@A]) -> Ord@A;
   @min:    (a: [#N, Ord@A]) -> Ord@A;
   ```
   At the call site, `instantiate_at_call` binds `A` to the caller's element type after checking
   `element <: Ord`/`Eq`, and substitutes it in both the parameter and the return type. The
   older bare-interface path in `try_interface_subtype_match` stays in place for signatures
   outside `ord.ty`, but no std signature relies on it any more.
4. **Doc-only alignment**. The `num`-only `@min`/`@max` entries in `base.ty` (doc-only T2) are
   removed so the documented and compiled contracts agree. `stdlib_declared_names()` derives its
   list from `R_T1_SOURCES`, so `@max`/`@min` are automatically known as TypR-owned names.

### Emitted R

Per decision 0034, generic stubs are generated in `generic_functions.R`:

```r
eq <- function(x, ...) UseMethod('eq', x)
compare <- function(x, ...) UseMethod('compare', x)
max <- function(x, ...) UseMethod('max', x)
min <- function(x, ...) UseMethod('min', x)
```

`crates/typr-cli/configs/src/std.R` supplies:

- `eq.Integer` / `compare.Integer` (with `erase()` before the native R comparison, per RFC 0033
  and decision 0044; atomic vectors carry class `c("Integer", "integer", "Any", "Generic")`);
- `max.default` / `min.default` calling `base::max(erase(a), ...)` and
  `base::min(erase(a), ...)` for atomic vectors (fixing the current `max.default`, which does not
  erase);
- `max.typed_vec` / `min.typed_vec`, mirroring `sort.typed_vec` and calling
  `typr_call_method("compare", ...)` to fold over composite elements that provide their own
  `compare` method.

Calls to `max(xs)` on `[int]` therefore dispatch through `UseMethod('max', x)` to `max.default`,
and `max(ps)` on `[Point]` (a `typed_vec`) to `max.typed_vec`. The generated R stays plain and
readable, with no additional runtime beyond the existing `std.R` helpers.

### Error messages

For a vector whose element type does not satisfy `Ord`, the compiler keeps the standard
`NoMatchingSignature` message, e.g.:

```
× Type error: No signature of function 'max' matches this call.
  ╭─[TypR/main.ty:2:1]
 1 │ let xs: [char] <- ["a", "b"];
 2 │ max(xs);
   · ─┬─
   ·  ╰── Called with 1 argument(s): ([any, char])
   ╰────
  help: 'max' exists but none of its signature(s) accepts these arguments:
            ([#N, Ord@A]) -> Ord@A
```

No new diagnostic code is introduced.

### Implementation sequence

The implementation should land in this order:

1. Fix `Type::to_interface` so receiver substitution is limited to function parameter types.
   Add unit coverage for `int <: Ord` with `compare: (int, int) -> int`, `bool <: Eq`, and
   the existing `(Self, Self) -> Self` behaviour. Exercise both interface-satisfaction paths,
   `interface_methods_satisfy` and `check_interface_satisfaction`.
2. Keep the T1 declarations in `crates/typr-cli/configs/std/ord.ty`: add the primitive `eq` and
   `compare` signatures, migrate `unique` and `sort` to `Eq@A`/`Ord@A`, and add `max` and
   `min`. Remove or align the contradictory doc-only `num` overloads in
   `crates/typr-cli/configs/std/base.ty`.
3. Implement the R methods in `crates/typr-cli/configs/src/std.R`. `eq.Integer` and
   `compare.Integer` erase TypR classes before comparing. `max.default` and `min.default`
   delegate to `base::max`/`base::min` after erasure. `max.typed_vec` and `min.typed_vec`
   fold with `typr_call_method("compare", ...)`, mirroring `sort.typed_vec`.
4. Regenerate the standard-library artifacts with `typr std`, then run `cargo build --workspace`,
   `typr syntax --check`, `cargo test --workspace`, and the relevant case suite. Generated
   `.bin` files are build inputs and must be included in the change.

The R implementation is intentionally split this way: atomic integer vectors use R's native
implementation after the TypR boundary is erased, while composite `typed_vec` values use the
element type's `compare` method. This follows the existing `sort.typed_vec` design and keeps
S3 generation under decision 0034.

### Regression cases and acceptance criteria

The implementation must add cases covering at least:

- `max([3, 1, 2])` has type `int` and evaluates to `3`.
- `min([3, 1, 2])` has type `int` and evaluates to `1`.
- `sort([3, 1, 2])` remains available and evaluates to `[1, 2, 3]`.
- A `[Point]` with a user-defined `compare(Point, Point) -> int` can be sorted and reduced by
  both `max` and `min`, preserving `Point` in the result.
- `max(["a", "b"])` is rejected until a later RFC or implementation adds `Ord` for `char`.
- the interface-derivation unit test covers the `bool` return-type trap using a synthetic
  `eq: (bool, bool) -> bool` signature; this RFC does not publish a `bool` instance.

The principal acceptance examples are:

```typr
let xs: [int] <- [3, 1, 2];
let m: int <- max(xs);     # 3
let n: int <- min(xs);     # 1
let s: [int] <- sort(xs);  # [1, 2, 3]

type Point <- list { x: int };
let compare <- fn(a: Point, b: Point): int { /* implementation-specific */ };
let ps: [Point] <- [Point:{x=1}, Point:{x=3}];
let big: Point <- max(ps); # Point{x=3}
```

Before the fix, the new cases should produce `OPEN`; after the fix they should be frozen and
run with `typr case run --status fixed`. The regression net includes cases 0086, 0087, 0088,
0007–0012, and 0116, in addition to the new cases.

## Verdict changes

No witness in `spec/witnesses/` changes verdict: none of them mentions `eq`, `compare`, `max`,
`min`, or `to_interface`'s return substitution.

## Gradual typing

Unannotated parameters stay `Any`: a function `let f <- fn(x) { max(x) }` remains accepted and
delegates to runtime dispatch on `x`, as before. Annotating `x: [#N, Ord@A]` opts into static
checking that the element type implements `Ord`. Adding `@eq`/`@compare`/`@max`/`@min` to the
typed standard library makes these names known to the checker where previously they were
undefined; it does not make previously rejected programs fail.

## Drawbacks

- `max.default`/`min.default` on atomic vectors delegate to `base::max`/`base::min`, so they do
  not literally call `compare` on every element; `compare` is used for composite (`typed_vec`)
  arrays. Two code paths must be kept consistent (notably around `NA`/`NaN` if other primitives
  implement `Ord` later).
- `@max` is no longer declared in the doc-only `base.ty` catalogue; tooling reading only that
  catalogue must read T1 sources for `max`/`min`.
- Exposing `eq` and `compare` as generic names means user code defining a local `eq`/`compare`
  function shares the S3 generic namespace; this is the same trade-off already accepted for
  `sort`, `unique`, `sum`, etc. (decision 0034).

## Rationale and alternatives

- **`Ord` + `compare` (chosen)** over adding `@max: ([#N, int]) -> int;` and `@max: ([#N, num]) ->
  num;`: it gives a single composable rule for `max`, `min` and `sort`, and lets user-defined
  types opt in with a `compare` function. The cost is fixing `to_interface` and adding runtime
  methods for `int`; no `int <: num` rule is needed (which would be unsound for TypR's distinct
  runtime representations).
- **`std.R` methods (chosen)** over TypR-sourced typed implementations: it matches the existing
  `ord.ty` / `std.R` split (`unique.default`, `sort.typed_vec`) and decision 0034's generated S3
  dispatch, without changing how T1 std sources are compiled.
- **Defining `Ord` on operators `<`/`>`** was rejected: `Ord` and `Eq` are already defined in
  `ord.ty` in terms of `compare`/`eq`, and TypR's built-in operators are not first-class
  interface methods dispatched by `UseMethod`.
- **Doing nothing** leaves `max([1, 2, 3])` broken and forces every project to redeclare numeric
  overloads of `max`.

## Prior art

R's `base::max`/`base::min` are internal S3 generics whose default methods call C-level
comparisons; S3 classes give `Integer` and `typed_vec` a natural dispatch point. Rust's
`Ord`/`Eq` traits and Haskell's `Ord` provide the static counterpart: `max` is a method of the
trait, and containers constrain their element type by the trait. TypeScript's structural
interfaces show the other end of the spectrum; TypR's interfaces are structural too, with S3
dispatch as the runtime mechanism (decision 0034).

## Unresolved questions

- Whether `eq`/`compare` should extend to `num`, `char` and `bool` (out of scope here; `num`
  raises the question of `NaN` ordering). `int` is the only primitive selected for this RFC.
- Whether `try_interface_subtype_match` should be removed now that `ord.ty` uses `I@Id`
  (tracked separately, see `cases/0288-bare-interface-in-array-loses-caller-type`).
- Whether `max`/`min` should accept a variadic list of vectors (`max(x, y, ...)`) as R does;
  this RFC covers the single-vector form `max(x)`.

## Future possibilities

Adding `Eq`/`Ord` instances for `num`, `char` and `bool`; adding `Neg`, `Show` and conversion
interfaces for primitives; variadic `max`/`min`. All explicitly out of scope for this RFC.

The native boundary must continue to erase TypR classes before calls to `base::max`, `base::min`,
or other native comparison functions, as required by decision 0044 and RFC 0033. A future design
that wants one comparison semantics for atomic and composite values will need to address `NA` and
`NaN` explicitly rather than silently replacing this split implementation.

## Implementation checklist

- [x] `cases/0290-int-vector-max-min-sort`, `cases/0291-max-on-char-vector-rejected`
- [x] Unit tests for `Type::to_interface` and both interface-satisfaction paths
- [x] `typr decision check` after any accompanying tooling decision is recorded
- [x] `typr syntax --check` (no lexeme changed)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
