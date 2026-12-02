- **Status:** draft
- **RFC PR:** we-data-ch/typr#0033
- **Tracking issue:** —
- **Implemented in:** not yet released (develop, uncommitted)
- **Start date:** 2026-12-02

# Erasure at the native boundary

## Summary

Two values of the same TypR type can have different R classes. That depends on the path that
built them: a constructor, a validator, a bare literal. R functions that look at the
representation of a value (`identical`, `all.equal`, `testthat::expect_equal`, `unique`,
`match`, `%in%`, `serialize`…) therefore disagree with the type checker. This RFC sets one rule:
**inside TypR, values keep their S3 classes; when a value leaves TypR for an R function, TypR's
own classes are removed (erased), and what comes back is re-tagged with its static type.** The
rule is attached to the *call of the R function*, not to a list of "dangerous" functions, so a
user function that wraps `identical` is covered without doing anything. The type checker does not
change. The emitted R gains an `erase()` call at those boundaries and a short helper in `std.R`.

## Motivation

Seen in framr (decision log 0044):

```typr
type Coords <- [2, int];
let center <- default();                           # Coords
center.move(right).move(up).expect_equal([1, 1]);  # type checks
```

```
target is Coords, current is numeric
Attributes: < Modes: list, NULL >
```

The left value is `structure(c(1L, 1L), class = c("Coords", "Array16", "Array0", "integer"))`. The
literal on the right is a bare `integer`. `testthat::expect_equal` compares attributes, so the
test fails even though the typing is correct.

The problem is not limited to `expect_equal`, and not to literals. Measured on `develop`
(0.6.2), 2026-12-02:

```typr
type Meters  <- num;
type Seconds <- num;
let m: Meters  <- 3.0;
let s: Seconds <- 3.0;
let mm <- fn(x: Meters): Meters { x };   # emitted as `mm.numeric`
mm(s);                                   # accepted: Meters ≡ Seconds ≡ num
```

| Expression | Static type | `class()` at run time |
|---|---|---|
| `m` | `Meters` | `numeric, Number, Any, Meters` |
| `mm(m)` | `Meters` | `numeric, Number, Any, Meters` |
| `mm(s)` | `Meters` | `numeric, Number, Any, Seconds, Meters` |
| `e[1]`, `rev(e)`, `c(e, e)` for `e: Coords` | — | `integer` (class lost) |

`identical(mm(m), mm(s))` is `FALSE`, although both are `Meters` with value 3. `unique(list(c, d,
e))` over three equal `Coords` returns 2 elements. `to_native()` does not help: it only knows
`Integer`/`Number`/`Character`/`Boolean`, so the class `Coords` stays in place.

### Why the type checker cannot see this

1. **Typing is structural, the run time is nominal.** TypR checks shape (FAQ §15): an alias is a
   transparent name, `[1, 0]` *is* a `Coords`, `Meters` *is* `Seconds`. The R `class` vector is a
   nominal tag, and `struct()` accumulates it along the value's history. A single static value
   therefore has several run-time representations. Because `Meters` and `Seconds` are the same
   type, no tag can be *the* canonical representation of a transparent alias.
2. **Inspecting functions break parametricity, and their signatures hide it.**
   `@expect_equal: (T, T) -> Empty` and `@identical: (x: Any, y: Any) -> bool` read as "does not
   look at what `T` is". In fact they compare the full R representation. The checker trusts the
   signature, so it has no reason to make representations agree. Inside a user wrapper
   `fn(a: T, b: T): bool { identical(a, b) }`, `T` is abstract: no coercion at the wrapper's call
   site can fix what happens in its body. That is why the fixes listed in 0044 (coerce to the
   unified static type at generic call sites) do not hold.

The problem belongs to how values are represented, not to any one function. Fixing it function by
function would leave every new wrapper exposed.

## Guide-level explanation

> **TypR values and R functions.** Inside TypR, a value carries S3 classes that TypR uses for
> method dispatch: a `Coords` has class `Coords`, so `center.move(right)` finds `move.Coords`.
> These classes are an implementation detail. When you pass a value to an R function (anything
> declared with `@`, `@extern` or `@importFrom`, or an untyped R function), TypR removes its own
> classes first, so R sees the plain shape: an `integer` vector, a `list`, a `numeric`. R's own
> classes (`factor`, `data.frame`, `Date`, R6, S4…) are kept.
>
> As a consequence, R equality matches TypR equality:
>
> ```typr
> let a: Coords <- [1, 1];
> identical(a, [1, 1]);        # TRUE
> a.expect_equal([1, 1]);      # passes
> let same <- fn(x: T, y: T): bool { identical(x, y) };
> same(mm(m), mm(s));          # TRUE
> ```
>
> When the R function returns a value whose type mentions your types, TypR puts the classes back,
> exactly as if you had written `let r: Point <- …`. When you pass a TypR function to an R
> function (`vapply(points, fn(p: Point): bool {…}, …)`), TypR wraps it so that it receives
> TypR values again.

How to teach it to an R user: *"TypR's classes stay inside TypR. R only ever sees what it would see
if you had written the code in R."*

## Reference-level explanation

### Which calls are boundaries

A call `f(a1, …, an)` is a **native call** when the transpiler emits it under its R name with no
TypR dispatch in between:

- `@extern` and `@importFrom` names (no generic stub, decision 0035);
- untyped R functions called through RFC-0028;
- `@`-declared standard-library names that get no stub in `generic_functions.R` (doc-only
  catalogue entries such as `identical`, `setequal`, `match`).

It is **not** a native call when:

- `f` is a TypR function. Its S3 methods are generated (decision 0034), and they need the classes;
- `f` is a standard-library generic with a stub (`expect_equal`, `unique`, `print`, `map`…). For
  those, the boundary is the hand-written `.default` method in `std.R` that forwards to R (see
  below);
- `f` is an operator or control form from `BLACKLIST` (`+`, `if`, `[`…). Their typing is concrete
  (`(int, int) -> int`), and `Ops.Integer` relies on the class.

### Rule 1: arguments are erased

At a native call, an argument is wrapped in `erase()` when its **declared parameter type** is
polymorphic: `Any`, a type variable, an interface, or a composite type that contains one of these
(`[#N, T]`, `list{a: T}`). An argument in a concrete position (`int`, `[#N, num]`) is left as is:
the signature already fixes its R shape, and the operators fall under this case.

### Rule 2: polymorphic results are re-tagged

If the declared return type of the native function mentions a type variable or interface of the
signature, and its instantiation at this call site is a type that TypR tags (an alias, a record,
a union), the result is emitted as if it were bound to an annotation of that type:
`r |> as.T()`. This reuses the code the transpiler already produces for `let r: T <- e`, including
the validators of decision 0038. Results typed `bool`, `int`, `Empty`, `Any`… are not touched.

### Rule 3: functions passed across are wrapped

A TypR function value passed at a native call, in any position, is wrapped. Each parameter of the
wrapper is re-tagged with the function's declared parameter type, and the result is erased:
`function(p) erase(f(as.Point(p)))`. This is the higher-order case of rules 1 and 2. Without it,
rule 1 breaks dispatch inside the callback. Measured: `lapply(erase(xs), function(c) move(c,
right))` fails with *no applicable method for 'move' applied to an object of class
"c('integer', 'numeric')"*. The wrapped form returns the right result.

### Rule 4: forwarding `.default` methods in `std.R` are boundaries

A `.default` method in `std.R` that forwards to an R function erases the arguments it forwards,
whenever that function looks at the representation:

```r
expect_equal.default <- function(a, b, ...) testthat::expect_equal(erase(a), erase(b), ...)
unique.default       <- function(a, ...) base:::unique.default(erase(a), ...)
```

The standard library is the only place where this is written by hand. It is a bounded list,
maintained by the TypR maintainers, never by users. The Phase C lint of `r_name_lint` already
inventories these forwarders and can check that each one erases.

### The `erase` helper

`erase` removes TypR's tags and the `typed_dim` attribute, recursively in lists, and keeps every
other class. The tags are listed in a registry: `std.R` declares the base ones, and the generated
`types.R` appends the project's own (it already lists them for its `as.T` functions).

```r
# std.R
# The registry is an environment: `load_module` evaluates each file in its own environment and
# copies bindings, so a vector extended by types.R would stay invisible to `erase`.
.typr_registry <- new.env(parent = emptyenv())
.typr_registry$tags <- c("Integer", "Number", "Character", "Boolean", "Any", "Generic",
                         "Tag", "Tuple", "Option", "Some", "None")
.typr_register_tags <- function(tags) {
  .typr_registry$tags <- union(.typr_registry$tags, tags)
  invisible(NULL)
}

erase <- function(x) {
  if (isS4(x) || is.environment(x) || is.function(x)) return(x)  # no TypR tag there
  cl <- oldClass(x)
  if (is.list(x)) {
    if (is.data.frame(x)) return(x)
    oldClass(x) <- NULL
    for (i in seq_along(x)) { e <- x[[i]]; if (!is.null(e)) x[[i]] <- erase(e) }
  } else if (is.null(cl)) {
    return(x)
  }
  attr(x, "typed_dim") <- NULL
  cl <- cl[!(cl %in% .typr_registry$tags)]
  # what is left may be the implicit class ("integer", "list"…): drop it
  if (length(cl) && all(cl %in% c(typeof(x), mode(x), "list", "numeric"))) cl <- NULL
  oldClass(x) <- cl
  x
}
```

```r
# types.R (generated)
.typr_register_tags(c("Coords", "Array16", "Array0", "Meters", "Seconds", "Point", "Record0"))
```

Prototype results (2026-12-02, R 4.x, on the `Coords`/`Meters`/`Point` programs above):

| Check | Result |
|---|---|
| `identical(erase(<Coords 1,1>), c(1L, 1L))` | `TRUE` |
| `testthat::expect_equal(erase(a), erase(c(1L, 1L)))` | passes |
| `identical(erase(mm(m)), erase(mm(s)))` | `TRUE` |
| `identical(erase(<Point>), list(x = 1L, y = 2L))` | `TRUE` |
| `Some(1)` → `list("Some", body = 1L)` | `TRUE` |
| `factor`, `data.frame`, `Date` | unchanged |
| atomic vector of 10⁶ `num`, 200 times | 2 ms in total |
| list of 10⁴ records | ≈ 0.2 s (≈ 20 µs per record) |

`erase` does not unwrap `Option` or flatten `typed_vec`: that is the job of `to_native`, which
lowers a TypR value to an R *convention* (`NULL` for `None`, …). `erase` only removes tags, so it
never changes the shape.

### Emitted R

**Direct native call.**

```typr
let a: Coords <- [1, 1];
identical(a, [1, 1]);
```
```r
`a` <- c(1L |> as.Integer(), 1L |> as.Integer()) |> identity() |> as.Coords()
identical(erase(a), erase(c(1L |> as.Integer(), 1L |> as.Integer())))
```

**User wrapper around a native function.** The call site of `same` does not change. Only the
native call inside its body does.

```typr
let same <- fn(x: T, y: T): bool { identical(x, y) };
same(mm(m), mm(s));
```
```r
`same.default` <- (function(x, y) {
  {
    identical(erase(x), erase(y))
  } |>
    as.Boolean()
}) |>
  as.Generic()

same(mm(m), mm(s))
```

**Standard-library generic.** The call site is unchanged. The fix lives in `std.R` (rule 4).

```typr
center.move(right).move(up).expect_equal([1, 1]);
```
```r
expect_equal(move(move(center, right), up), c(1L |> as.Integer(), 1L |> as.Integer()))
# std.R: expect_equal.default <- function(a, b, ...) testthat::expect_equal(erase(a), erase(b), ...)
```

**Polymorphic result (rule 2)**, with an extern `@first: (x: [#N, T]) -> T;` and `ps: [#3, Point]`:

```r
`p0` <- first(erase(ps)) |> as.Point()
```

**Function passed across (rule 3)**, with `@vapply: (x: [#N, T], f: (T) -> U, v: Any) -> [#N, U];`:

```typr
vapply(coords, fn(c: Coords): bool { c.move(right) == [1, 1] }, true);
```
```r
vapply(erase(coords), function(c) erase((function(c) {
  { move(c, right) == c(1L, 1L) } |> as.Boolean()
})(as.Coords(c))), erase(TRUE))
```

The last form is the least readable. See *Drawbacks*.

### Typing rules and error messages

None change. The rule is a transpiler rule driven by information the checker already has: the
declared parameter types of the callee and the instantiated return type. No new diagnostic is
produced, because erasure never fails. A re-tagging that fails validation (rule 2) fails with the
existing validator message: `Validation failed for type Point: …`.

### Interaction with what already exists

- **Decision 0034 (generated S3).** Unchanged: TypR functions are still emitted as `name.Class`,
  and their arguments keep their classes.
- **Decision 0035 (no stub for `@extern`/`@importFrom`).** That is exactly what makes these calls
  native, so the two decisions agree.
- **Decision 0038 (validators check the full type).** Rule 2 reuses `as.T`, so a result coming
  back from R is validated like any annotated binding.
- **RFC-0028 (untyped R functions).** Their parameters are `Any`, so every argument is erased.
  The result is `Any`, so nothing is re-tagged.
- **`cat.default`** already lowers its arguments with `to_native`. It stays as is, because
  printing is a convention and not a comparison.
- **`Foreign<T>`** values have no TypR tag (`Foreign <- function(x, ...) x`), so `erase` is the
  identity on them.

## Gradual typing

Untyped code calls untyped R with `Any` arguments, so every argument goes through `erase`. A value
that was never typed carries no TypR tag, and `erase` returns it unchanged: atomic values exit on
the first test, lists are walked once. Behaviour is identical to today, with a run-time cost on
large untyped lists (see *Drawbacks*). Nothing forces annotations.

## Drawbacks

- **Run-time cost on lists.** `erase` copies a list in order to walk it. About 20 µs per record:
  invisible in tests, noticeable in a loop that calls `identical` on large lists of records. A
  type-directed specialisation (below) removes it when the static type has no tag.
- **Readability of the emitted R.** `erase(...)` appears at every native call with a polymorphic
  argument, and wrapped callbacks (rule 3) are heavy. That goes against the spirit of 0014 (plain
  R, still `proposed`). The helper itself is 15 lines and shown above.
- **A registry is a global.** `.typr_registry` is an environment shared by a package. A value tagged by
  *another* TypR package keeps its foreign tags (see *Unresolved questions*).
- **S3 methods written in TypR for an R generic called natively lose dispatch.** If a user writes
  a method that an R package expects to dispatch to (a `toJSON` hook, say) and calls that package
  directly, erasure removes the class that would have selected the method. That needs an opt-out
  (see *Unresolved questions*).
- **The standard library still has a hand-written list** (rule 4). It is bounded and lintable,
  but it is a list.

## Rationale and alternatives

The options listed in decision 0044, compared with this one:

1. **Lower the arguments function by function** (`to_native` in `expect_equal.default`). That is
   rule 4 alone. It leaves user wrappers and `@extern` exposed, and the list grows every time
   someone meets the bug. Rejected as a general rule, kept as rule 4 for the standard library.
2. **Coerce to the unified static type at generic call sites** (`expect_equal(x, as.Coords(…))`).
   This does not reach the body of a generic wrapper, where `T` is abstract. It also has no answer
   for `Meters`/`Seconds`: they unify, but there is no single tag for them. Rejected.
3. **Normalise every value on binding.** That is option 2 everywhere. The same objection applies,
   and every binding pays a validator.
4. **Do nothing; users write the constructor.** It leaves a permanent trap, and the user cannot
   fix the generic-wrapper case anyway.
5. **Make aliases nominal** (`type` behaves like a Haskell `newtype`; `[1, 0]` is not a `Coords`
   without a constructor). That would make the representation canonical, and it is the only
   other coherent option. But it reverses structural typing, which the documentation presents as
   a founding choice. It stays available through `opaque`.
6. **A marker attribute instead of a registry** (`attr(x, "typr_tags")` records which classes
   TypR added). This works across packages with no registry, but it adds an attribute to every
   value that R code can see, and it is one more thing for R operators to keep or drop. It is
   kept as the fallback if cross-package erasure proves necessary.

Cost of doing nothing: every test that compares a value of an alias type to a literal fails at run
time despite correct typing. So does every use of `unique`/`match`/`%in%` on values built by
different paths, and every user wrapper around them.

## Prior art

- **R / vctrs.** `vctrs::vec_proxy_equal()` lets a class say which representation is used for
  equality. This RFC makes the same move, with the proxy fixed by the language. testthat 3e
  offers `expect_equal(ignore_attr = …)`, a per-call escape that is too broad (it also ignores
  `names`, `levels`) and has to be remembered at every call.
- **R / S4.** `setClass("Meters", contains = "numeric")` has the same issue: `identical()`
  distinguishes the S4 object from the bare number. R users already know that classed values do
  not compare equal to bare ones. The difference is that TypR adds the classes behind the user's
  back.
- **TypeScript, Java generics.** Types are erased at run time. TypeScript's "branded" nominal
  types (`number & { __brand: "Meters" }`) exist only statically, which is why `===` works on
  them.
- **Haskell `newtype`.** Nominal for the checker, erased at run time (`coerce` is free).
- **Typed Racket.** Contracts at the boundary between typed and untyped code, with wrapping of
  higher-order values (Findler & Felleisen, 2002). Rule 3 is that wrapping.
- **Parametricity** (Reynolds 1983; Wadler, *Theorems for free*, 1989). A function of type
  `(T, T) -> bool` cannot inspect `T`. R's `identical` does, so its honest type is "compare the
  erased representations", and that is what this RFC emits.

## Unresolved questions

To settle before merge:

- **Concrete positions.** Should rule 1 also erase arguments in concrete positions (`[#N, int]`)?
  This RFC says no, to keep the operators out and the emitted R small. Is there a known R
  function, typed concretely, that still inspects classes?
- **Opt-out spelling.** How does a declaration say "this R function wants TypR's classes" (a
  natively called S3 generic, as in *Drawbacks*)? One candidate is a doc-comment key in the
  declaration block, `#! boundary: keep`, which leaves the syntax manifest untouched (decisions
  0026, 0041).
- **Validation on re-tagging.** Should rule 2 run the validators (`as.T`, consistent with 0038)
  or only put the classes back (cheaper, and the signature is already an author's assertion as in
  RFC-0028)?

To settle during implementation:

- **Cross-package values.** A registry per package, a shared registry in an option, or the marker
  attribute of alternative 6.
- **`erase` and `to_native`.** Should `to_native` be redefined as `erase` followed by the
  convention lowering (`Option` → `NULL`, `typed_vec` → atomic), so that the two cannot drift?

## Future possibilities

- **Type-directed specialisation.** When the instantiated static type of an argument has no tag
  (`int`, `[#N, num]`, `Any` from untyped R), emit nothing. When it is a known alias of an atomic
  type, emit `unclass(x)` instead of the walk. This removes most of the run-time cost and most of
  the noise in the emitted R.
- **Canonical tags.** This RFC makes comparisons ignore the tags. Separately, the tags themselves
  could be made canonical: one order instead of `struct()` appending and `as.Coords` prepending,
  no accumulation (`Seconds, Meters` on a `Meters`), and the same dispatch class for scalar and
  array aliases (`mm.numeric` against `move.Coords`). That is its own RFC or a set of cases.
- **Class loss inside TypR.** `e[1]`, `rev(e)`, `c(e, e)` drop the class of a `Coords`. This is
  not a comparison problem, and it is left to its own decision.

## Implementation checklist

- [x] `cases/NNNN-slug/` for: alias vs literal under `expect_equal` (0149); alias under a user
      `identical` wrapper (0150, `Coords` rather than `Meters`/`Seconds`: `@extern` already applies
      `to_native`, which hides the `Meters` case); `unique` over values built by different paths
      (0151); a callback passed to a native function (0152). All four are `open`.
- [x] `erase` and `.typr_tags` in `std.R`; `types.R` appends the project's tags. `erase` was
      not called by the transpiler at this step (rules 1 to 3 followed, see below). `Context::get_type_anotations`
      ends `types.R` with `.typr_tags <- c(.typr_tags, …)`, built from the class names of the
      `as.T` casts (R's implicit classes excluded). `crates/typr-mcp/data/std.R` is kept
      identical to `configs/src/std.R`. Checked: `erase(<Coords>)` is identical to `c(1L, 1L)`,
      and a `factor` is unchanged. The cases 0149 to 0152 stay `open`.
- [x] Rule 4 applied to the forwarding `.default` methods of `std.R`, checked by the Phase C lint.
      `expect_equal.default` (now `function(a, b, ...)`) and `unique.default` erase what they
      forward; `crates/typr-mcp/data/std.R` is kept identical. `r_name_lint.rs` gains
      `REPRESENTATION_INSPECTING_FORWARDERS` and `forwarders_missing_erase`, with a test that fails
      if one of those `.default` methods stops calling `erase(`. The other forwarders (`max`, `min`,
      `sum`, `sort`, `append`, `replace`…) do not compare representations and are left alone. The
      cases 0149 to 0152 stay `open`; the transpiler does not emit `erase()` yet (rules 1 to 3).
      0149 still fails after this step, and its cause has not been investigated.
- [x] Rules 1 to 3 in the transpiler (`to_r_function_app`, `@extern` and `@importFrom` branches).
      Rule 1: an argument whose declared parameter type is polymorphic (`Any`, type variable,
      interface, or a composite containing one) is emitted `erase(to_native(x))` for `@extern`
      (`to_native` still lowers `Option`/`typed_vec` first) and `erase(x)` for `@importFrom`;
      concrete positions are untouched. Rule 2: when the declared return type is polymorphic and
      the call site instantiates it with an alias, the result gets `|> as.T()` (the validators run).
      Rule 3: a TypR function passed to a native call is wrapped
      `function(x) erase(f(as.T(x)))`, calling the generic `f`, not the resolved method (this also
      fixes the `to_native(move.integer)` emission of case 0152). Helpers: `is_polymorphic_param`,
      `retag_native_result`, `wrap_callback_for_native`, `native_argument` in
      `transpiling/mod.rs`.
      Two fixes were needed on the way: the registry became an environment (`.typr_registry`,
      `.typr_register_tags`), because the project loader copies bindings between per-file
      environments and `types.R` could not extend a vector seen by `erase`; and the registry now
      holds every alias name (inline constructors add `ArrayN` supertypes that have no `as.T`
      cast). `erase` returns S4 objects, environments and functions unchanged (it broke
      `Matrix`: case 0022). Cases 0149 to 0152 pass and are frozen; the goldens of 0101, 0102 and
      0127 were refrozen (they differed because of earlier `std.R` changes). `cargo test
      --workspace` passes.
- [ ] Documentation PR on `we-data-ch/typr.github.io` (`concepts/known-pitfalls.md`, interop
      page), landing in the same release
- [ ] Decision 0044 moved to `accepted`, pointing to this RFC
- [ ] `Implemented in:` filled in above
