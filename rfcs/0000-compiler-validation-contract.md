- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-03

# A machine-readable validation contract for the R code TypR generates

## Summary

TypR already emits constructors and `validate_<Type>` functions that check a value against its
declared type. This RFC makes that output usable by R code that was not written in TypR, such as
the `typrtools` package, without changing what any existing program does. Five additions: (1)
validation failures are signalled as classed conditions carrying `type`, `path`, `expected`, and
`actual`, with the message text unchanged; (2) every `@pub` type gets a `validate_<Type>`, scalar
aliases included; (3) each package gets a generated registry mapping type names to their
generated functions and metadata; (4) an opt-in `coerce_<Type>` performs the lossless
conversions and then validates; (5) `typr build --check` detects stale generated files, and
`typr schema` describes the generated functions.

## Motivation

`typrtools` (see its `rfcs/0000-project-idea.md`) wants R developers to define contracts in TypR
and use them from plain R: `validate(x, "User")`, `coerce(x, "User")`, `type_info("User")`. An
inventory of `typr 0.7.0` (`typrtools/rfcs/0000-phase1-inventory.md`) shows what already works
and what does not.

Already there: `User(...)`, `as.User`, `validate_User` check each field's full type (decisions
0038 and 0039), `typr schema` exports the declarations as versioned JSON (decision 0040), and
generated code runs without the binary.

Five gaps, each reproducible:

```typr
@pub
type Role <- "admin" | "user";
@pub
type Age <- int & (>= 0);
@pub
type User <- list { id: int, role: Role, age: Age };
```

1. **Failures are plain strings.** `validate_User(list(id = "42", ...))` calls
   `stop("Validation failed for type User: field 'id' must be of class integer")`. The only way
   to know which field failed is to parse that sentence. A Shiny app, an API layer, or a test
   cannot say `expect_error(..., class = ...)` or read the path.
2. **No validator for a scalar alias.** `validate_Role` and `validate_Age` do not exist. The
   `"admin" | "user"` constraint is enforced when `Role` is a field of `User`, never on a bare
   value. Records, data frames and array aliases have one (`validate_Tags` is emitted), so
   the rule is inconsistent as well as incomplete.
3. **No registry.** `.typr_register_tags(c(..., "Role", "User"))` is a flat list of names. Nothing
   says that `"User"` is a record, which function validates it, or which package declared it.
   R code that receives the string `"User"` has to guess `get0("validate_User")` and hope no
   other package defines the same name.
4. **No coercion.** `as.User(list(id = "42"))` fails: `as.<Type>` validates, it never converts.
   Data from JSON, CSV, and HTTP arrives as strings and doubles. Every consumer rewrites the
   same `"42"` → `42L` rules, which is the duplication the typrtools RFC is meant to avoid.
5. **Staleness is invisible.** Nothing in `R/*.R` records which compiler or which sources
   produced it. In CI, `typr build` followed by `git diff --exit-code` is the only check, and it
   cannot tell a changed compiler from changed sources.

## Guide-level explanation

### Classed validation errors

Nothing changes for code that catches errors generically. Code that wants more can:

```r
res <- tryCatch(
  validate_User(list(id = "42", role = "admin", age = 3L)),
  typr_validation_error = function(e) e
)
res$type      # "User"
res$path      # "id"
res$kind      # "wrong_class"
res$expected  # "integer"
res$actual    # "character"
conditionMessage(res)
#> "Validation failed for type User: field 'id' must be of class integer"
```

The message is byte-for-byte what 0.7.0 prints. Tests that match messages keep passing.

### Validators for every public type

```r
validate_Role("admin")   # returns "admin"
validate_Role("guest")   # error, class typr_validation_error, kind "not_in_set"
validate_Age(-1L)        # error, kind "refinement"
```

A scalar validator returns its argument unchanged and does **not** add a class: it is a check, not
a boxing. `as.Role` is unchanged.

### The registry

Each package that declares `@pub` types gets a generated, always-in-sync object:

```r
mypkg:::.typr_registry$User
#> $name "User"       $kind "record"        $package "mypkg"
#> $constructor "User" $validator "validate_User" $coercer "coerce_User"
#> $fields list(id = ..., role = ..., age = ...)
```

Consumers look a type up by `(package, name)` and call the named function, so two packages that
both define `User` do not collide.

### Coercion, opt-in

```typr
#! coerce
@pub
type User <- list { id: int, role: Role, age: Age };
```

```r
coerce_User(list(id = "42", role = "admin", age = 3))
#> list(id = 42L, role = "admin", age = 3L)   # class "User", validated
coerce_User(list(id = "4x2", role = "admin", age = 3))
#> error, class typr_coercion_error: field 'id': cannot convert "4x2" to integer
```

Only lossless conversions happen (table below). Anything else is an error, never a silent
`NA`. After conversion the value goes through `validate_<Type>`, so what `coerce_` returns always
satisfies the type.

### Staleness

```bash
typr build --check   # builds in memory, compares with R/, exit 1 if different
```

## Reference-level explanation

### 1. Classed conditions

**Runtime helper** in `std.R`, emitted once per package:

```r
typr_fail <- function(type, path, kind, expected, actual, message) {
  stop(structure(
    class = c(paste0("typr_", kind, "_error"), "typr_validation_error", "error", "condition"),
    list(message = message, call = NULL,
         type = type, path = path, kind = kind,
         expected = expected, actual = actual)
  ))
}
```

`validators.rs` currently builds `if (!cond) stop("<text>")` in `fail_unless`, the `anyNA` branch,
the missing-fields block, `typr_check_enum`, and `typr_check_refinement`. Each is replaced by a
`typr_fail(...)` call (or, for the two runtime helpers, takes the extra arguments). The
`<text>` argument is the same string, so messages do not change.

Fields:

| Field | Meaning |
|---|---|
| `type` | The type being validated (`"User"`). |
| `path` | Field path inside it: `"id"`, `"adresse$ville"` (same notation the messages use), `""` for a bare value. Array elements append `[i]` (see Unresolved questions). |
| `kind` | `missing_field`, `wrong_class`, `na`, `not_in_set`, `refinement`. |
| `expected` | A string: `"integer"`, `"one of \"admin\", \"user\""`, `">= 0"`. For `missing_field`, the field name. |
| `actual` | `class(x)[1]` for `wrong_class`, `format(value)` for `not_in_set` and `refinement`, `"NA"` for `na`. |

Condition classes are `c("typr_<kind>_error", "typr_validation_error", "error", "condition")`.
A `call` of `NULL` matches the existing refinement path, which already uses `call. = FALSE`.
Plain `stop(text)` today does record a call; this is the one observable difference, and it is
only visible in `conditionCall()` and in the "Error in f():" prefix on the console.

The first failure aborts, as today. Collecting all failures is out of scope (see Future
possibilities).

### 2. `validate_<Type>` for every `@pub` type

Extend the generator that emits `validate_Tags` so it also covers aliases whose definition is an
atomic type, a literal union, or a refinement of one. The body reuses `Checker::check` with
`path = ""` and `accessor = "x"`. The function returns `x` untouched.

Not covered, same rule as decision 0038: generics, functions, tagged unions. For them no validator
is emitted and the registry entry has `validator = NULL`.

### 3. Registry

A generated file `R/typr_registry.R` (included after `types.R`; ordering follows the existing
`@include` convention):

```r
.typr_registry <- list(
  User = list(
    name = "User", kind = "record", package = "mypkg", exported = TRUE,
    constructor = "User", validator = "validate_User", coercer = "coerce_User",
    fields = list(id = list(type = "int", optional = FALSE), ...)
  ),
  Role = list(name = "Role", kind = "alias", validator = "validate_Role", ...)
)
attr(.typr_registry, "generator") <- list(
  compiler = "0.8.0", schema_version = 2L, sources = "sha256:..."
)
```

Only `@pub` types appear. Function names are stored as strings, so consumers resolve them with
`get(name, envir = asNamespace(package))` and a type from another package is reached through that
package's namespace. The registry content is the `typr schema` output for the same types plus
the `constructor/validator/coercer` names, so both come from one source in the compiler.

`sources` is a hash of the `.ty` files in module order. `compiler` is
`env!("CARGO_PKG_VERSION")`. Neither contains a path or a timestamp, so generation stays
reproducible.

### 4. `coerce_<Type>`

Generated only for types marked `#! coerce`, following decision 0041 (annotations are metadata,
never types: the annotation changes what is emitted, not what type-checks). The exact spelling is
open (see Unresolved questions).

Conversion table, applied per field according to its declared type:

| Declared | Accepted input | Result |
|---|---|---|
| `int` | integer; double with `x == trunc(x)`; character matching `^[+-]?[0-9]+$` | `integer` (error on overflow) |
| `num` | numeric; character parseable by `as.numeric` and not `NA`/`NaN`/`Inf` unless written so | `numeric` |
| `bool` | logical; `"TRUE"`/`"FALSE"` only | `logical` |
| `char` | character | unchanged. No number-to-string conversion. |
| literal union, refinement | coerced as the base type, then the set/refinement check | |
| `T \| na` | `NA` of any atomic type, or `NULL` | `NA` of the field's class |
| array `[T]` | vector or list of length ≥ 0; each element coerced as `T` | |
| nested record | list; coerced recursively | |
| anything else | must already be valid | unchanged |

Rules: no coercion from one type to another that loses information (`3.5` → `int` fails); empty
string is not `NA`; names are matched exactly; unknown fields are kept, as in `validate_`.
Failure signals `typr_coercion_error`. It does not inherit `typr_validation_error`, so callers can
tell "could not convert" from "converted but invalid". It carries the same
`type`, `path`, `expected`, `actual` fields and `kind = "cannot_convert"`.

After conversion the generated code calls `as.<Type>`, so the value gets its class and passes
`validate_<Type>` and the user `validate()` hook.

### 5. `typr build --check` and the extended schema

`--check` runs the normal pipeline and writes into a temporary directory, then compares file
contents with `R/` (only the files typr generates: not hand-written ones). Exit code 0 when
identical, 1 when different, listing the differing files; 2 on a compile error. It never writes to
`R/`.

`typr schema` moves to `"version": 2`. Version 1 fields are unchanged, so a consumer reading
`types.<Name>.kind` and `fields` keeps working. Added per type: `exported`, `package`,
`generated: { constructor, validator, coercer }`, and a top-level `generator: { compiler,
sources }` identical to the registry's attribute. Fields carry `optional` (true when the type
includes `na`) so consumers do not have to recompute it from the `type` string.

### Interaction with what already exists

- **Decisions 0038 and 0039** are unchanged: the same checks run, in the same order.
- **`--checked`** (`typr_assert_type`) is a separate mechanism and is not changed.
- **User `validate()` hook** (`validate.default` in `std.R`) still runs after `validate_<Type>` in
  `as.<Type>`. `validate_<Type>` itself does not call it, as today.
- **Other targets** (`rust`, RFC 0032): the registry and coercion are R-target features. The
  schema extension is target-independent.

### Error messages

Unchanged for validation. New ones:

```
Coercion failed for type User: field 'id' cannot convert "4x2" to integer
Coercion failed for type User: field 'age' cannot convert 3.5 to integer without loss
typr build --check: R/main.R is out of date (sources changed since it was generated)
typr build --check: R/main.R differs: generated by typr 0.7.0, this is 0.8.0
```

### Emitted R

All additions are readable R. The size cost is one `typr_fail(...)` call per check instead of one
`stop(...)`, a small file for the registry, and (opt-in) one `coerce_` function per marked type.

## Verdict changes

No existing witness changes its verdict: all existing programs compile and behave the same,
except `conditionCall()` on validation errors (see §1). New witnesses, each `#@pending` until
implemented:

```typr
#@witness RFC-0000-classed-error
#@expect compiles
#@pending RFC-0000
@pub
type User <- list { id: int };
# R side: tryCatch(validate_User(list(id = "x")), typr_validation_error = function(e) e$path) == "id"
```

```typr
#@witness RFC-0000-scalar-validator
#@expect compiles
#@pending RFC-0000
@pub
type Role <- "admin" | "user";
# R side: validate_Role("guest") signals kind "not_in_set"
```

(The R-side assertions belong in `cases/`; the witness only pins that the source compiles.)

## Gradual typing

None of the additions touches code that is unannotated or written in R. Types the compiler cannot
check at runtime (generics, functions) keep the current rule: presence only. The registry lists
them with `validator = NULL` so a consumer can say "no runtime contract" instead of failing to
find a function.

## Drawbacks

- **Condition shape becomes a contract.** Once `kind`, `path`, and the class names ship, renaming
  them is a breaking change for users who matched on them. The set above is deliberately small.
- **`call = NULL`** changes the console prefix on validation errors.
- **Larger generated files.** The registry and per-check helper calls add lines to packages that
  never use `typrtools`.
- **Two sources for field types** (registry and schema) unless both are produced by the same
  function in the compiler, which §3 requires.
- **Coercion is a policy**, and any table is arguable. `"TRUE"` → `TRUE` but not `"yes"`; `"1"` →
  `1L` but not `"1.0"`. The table is documented and tested, and opt-in limits the blast radius.

## Rationale and alternatives

- **Parse the message in `typrtools`.** Works today, breaks at the first reworded message, and
  cannot recover `path` for nested fields reliably. The compiler already has the information when
  it writes the message.
- **Keep one error class, put detail in `attr()`.** Subclasses per kind let callers use
  `tryCatch(..., typr_not_in_set_error = ...)` and `testthat::expect_error(class = )` directly.
- **Registry as JSON.** Needs a parser at load time and breaks the "no external dependency at
  runtime" goal. An R object is loaded for free with the namespace. The JSON stays available via
  `typr schema`.
- **Coercion implemented in `typrtools` from the schema.** Possible and cheaper to ship, but then
  the rules live outside the compiler and drift from it, which the typrtools RFC §9 forbids
  ("coercion rules are decided by TypR").
- **Always generate `coerce_`.** Simpler for consumers, but every package pays for code most
  never call. Opt-in per type keeps default output unchanged.
- **Doing nothing** costs little for TypR users and blocks the typrtools package, which would
  otherwise reimplement validation.

## Prior art

- **R:** `checkmate` (assertion functions raising plain errors), `vctrs::vec_cast` (the closest
  model for lossless-cast semantics: `vctrs::vec_cast("42", integer())` errors rather than
  guessing), `rlang::abort(class = ...)` for classed conditions with fields, `S7` validators.
- **Other languages:** Pydantic distinguishes validation from coercion and offers a strict mode;
  Zod separates `parse`/`safeParse` and returns error issues with a `path` array, which the `path`
  field here mirrors; Rust's `serde` errors carry a field path. In each case the structured error
  became the part users built tooling on, which is the argument for fixing its shape now.

## Unresolved questions

Before merge:

- **Coercion annotation spelling.** `#! coerce` assumes the `#!` metadata of decision 0041 can
  carry a flag. If not, `@coerce` or a build option `--coerce` are the alternatives.
- **Array element paths.** `tags[2]` or `tags.2`? The existing messages do not index elements.
- **Registry location.** `.typr_registry` in the namespace versus an exported accessor
  `typr_registry()`. The former needs `:::`, the latter adds a name to every package's exports.

During implementation:

- Should `typr_fail` live in `std.R` (copied into each package) or be a tiny shared dependency?
  `std.R` keeps the "no runtime dependency" property; a version mismatch between copies is then
  possible and the `generator` attribute helps detect it.
- `exported` for types in a sub-module: how `package` and `module` are reported.

## Future possibilities

- Collect all failures (`validate_User(x, all = TRUE)` returning a list of conditions).
- JSON Schema / OpenAPI generation from the extended schema.
- A `typr` data-frame validator reporting per-row failures.
- Tooling that reads `generator` to offer `typr upgrade`-style regeneration hints.

## Implementation checklist

- [ ] `typr_fail` helper in `std.R`; replace `stop(...)` in `validators.rs` (`fail_unless`, `anyNA`,
      missing fields) and in `typr_check_enum`, `typr_check_refinement`, `typr_check_fields`
- [ ] `cases/NNNN-classed-validation-error/`: class, fields, and message unchanged
- [ ] `validate_<Alias>` for scalar/literal/refined `@pub` aliases
- [ ] Registry file generation, `generator` attribute, `typr schema` v2
- [ ] `coerce_<Type>` and `typr_coercion_error`, table-driven tests for each row
- [ ] `typr build --check`, exit codes, CI example in the docs
- [ ] Decision entries (`typr decision`) for the error contract and the coercion table
- [ ] `typr syntax --write` if a lexeme changed (grammars are generated)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
