- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-03

# Follow-ups to the validation contract: coercion through aliases, registry fields, source hash, refinement messages

## Summary

`rfcs/0000-compiler-validation-contract.md` shipped in `typr 0.7.1`. Using it from `typrtools`
turned up four places where the output does not do what that RFC says. None changes the language:
each brings the generated R in line with an existing text. (1) `coerce_<Type>` does not convert a
field whose type is an alias of a refined type; (2) `.typr_registry` always has `fields = list()`;
(3) `generator$sources` is the empty string `"sha256:"`; (4) a refinement violation reports
`expected = "refinement"` instead of the constraint, and a bare-value error says `field ''`.

## Motivation

Reproduced with `typr-cli 0.7.1` on:

```typr
@pub
type Role <- "admin" | "user";
@pub
type Age <- int & (>= 0);
#! coerce
@pub
type User <- list { id: int, role: Role, age: Age, nick: char | na };
```

**1. Coercion stops at a refined alias.**

```r
coerce_User(list(id = "42", role = "admin", age = 3, nick = NA))
#> Error: Validation failed for type User: field 'age' must be of class integer
#>   class: typr_wrong_class_error
coerce_User(list(id = 1L, role = "admin", age = 3.5, nick = "a"))
#> same error, but this one should be typr_cannot_convert_error ("3.5 loses information")
```

The contract RFC says conversion is applied "per field according to its declared type" and that
`3.5` → `int` is `cannot_convert`. In `validators.rs`, `coerce_fields` resolves an alias with
`resolve_alias`, then matches on `Type::Integer`, `Type::Number`, `Type::Boolean`. `Age` resolves
to `int & (>= 0)`, an intersection/`Refined` type, which matches none of them, so no
`typr_coerce_int` is emitted. The same happens for an alias of an alias, for a literal union of
integers, and for the elements of an array (`[Age]`), which the contract table lists as coerced
element by element.

**2. The registry has no fields.** `write_typr_registry` in `crates/typr-cli/src/project.rs`
writes `fields = list()` as a literal. The data exists (`typr schema` lists it) but R code cannot
read it without the binary. `typrtools::type_info("User")` therefore prints the type's functions and
nothing else, and the contract RFC §3 shows `fields` populated.

**3. `sources` is empty.** The same function formats `sources = "sha256:{}"` with `""`. The
contract RFC says it is a hash of the `.ty` files in module order. Without it the registry cannot
tell a consumer that it is out of date, and `typrtools` cannot implement the version check of its own
RFC (§10.1, §10.2) from R.

**4. Refinement errors are vague.**

```r
tryCatch(validate_Age(-1L), error = function(e) e[c("expected", "actual", "path")])
#> $expected "refinement"   $actual "-1"   $path ""
conditionMessage(...)
#> "Validation failed for type Age: field '': Type refinement violation at validate_Age: value -1 is out of bounds [0, Inf)"
```

`expected` is the literal word `"refinement"` (`refinement_check` hardcodes it), where the contract
RFC says it is the constraint (`">= 0"`). A caller that wants to show the user what was expected
has to parse the message. For a bare value the path is empty and the message prints `field ''`,
which reads as a bug.

## Guide-level explanation

After this RFC:

```r
coerce_User(list(id = "42", role = "admin", age = 3, nick = NA))
#> list(id = 42L, role = "admin", age = 3L, nick = NA_character_)   # class "User"

e <- tryCatch(coerce_User(list(id = 1L, role = "admin", age = 3.5, nick = "a")),
              error = function(e) e)
class(e)  #> "typr_cannot_convert_error" "typr_coercion_error" "error" "condition"
e$path    #> "age"
e$expected #> "integer"

e <- tryCatch(validate_Age(-1L), error = function(e) e)
e$expected #> ">= 0"
e$path     #> ""
conditionMessage(e)
#> "Validation failed for type Age: value -1 is out of bounds [0, Inf)"

.typr_registry$User$fields$age
#> list(type = "Age", optional = FALSE, base = "int", refine = list(...))
attr(.typr_registry, "generator")$sources
#> "sha256:9f2c…"          # changes when a .ty file changes
```

Nothing for a TypR user to learn: values that used to fail with the wrong error now convert or
fail with the right one.

## Reference-level explanation

### 1. Coercion resolves to the base atom

Replace the one-level match in `coerce_fields` by a function `coercion_base(context, typ) ->
Option<Base>` where `Base` is `Int | Num | Bool | Char`, defined as:

| Type | Base |
|---|---|
| `int`, `num`, `bool`, `char` | itself |
| alias | `coercion_base` of its definition (`resolve_alias`), with a visited set against recursive aliases |
| `T & (refinement)`, `Refined(T, _)`, `Exact(T)` | `coercion_base(T)`; the refinement is left to `validate_` |
| union of literals of one class (`"a" \| "b"`, `1 \| 2`) | that class |
| `T \| na` | `coercion_base(T)`; `NA` and `NULL` are left alone, as today |
| anything else | none: the field is not converted |

`char` yields no helper (no number-to-string conversion), as in the contract table. The helper
call lines stay the ones emitted today. What changes is the type they are selected for.

Array fields. The contract RFC says `[T]` is coerced element by element, `coerce_fields` does not
do it today. Emit `x[["f"]] <- typr_coerce_each(x[["f"]], typr_coerce_<base>, type, "f")` when
`coercion_base` of the element type is `Int`, `Num` or `Bool`. `typr_coerce_each` applies the
helper to each element and reports the failing index in the path (`tags[2]`). Nested records are coerced by calling the same generated conversion code inline on
the sub-list; this follows decision 0038's rule of not relying on `coerce_<Other>` being in scope.

Conversion order is unchanged: convert, then `as.<Type>`, which validates. `3.5` for `Age` is now
refused by `typr_coerce_int` (`cannot_convert`, `expected = "integer"`) before the refinement is
reached.

### 2. Registry fields

`write_typr_registry` writes, for every entry, the declaration that `export_schema` already
builds, converted to an R list literal, instead of `fields = list()`:

```r
User = list(
  name = "User", kind = "record", package = "probe", exported = TRUE,
  constructor = "User", validator = "validate_User", coercer = "coerce_User",
  fields = list(
    id   = list(type = "int", optional = FALSE),
    role = list(type = "Role", optional = FALSE, enum = c("admin", "user")),
    age  = list(type = "Age", optional = FALSE, base = "int",
                refine = list(lo = 0, lo_open = FALSE, hi = NULL)),
    nick = list(type = "char", optional = TRUE)
  )
),
Role = list(name = "Role", kind = "alias", ..., fields = list(),
            base = "char", enum = c("admin", "user")),
Age = list(name = "Age", kind = "alias", ..., fields = list(),
           base = "int", refine = list(lo = 0, lo_open = FALSE, hi = NULL))
```

The values come from the same `schema` object that `typr schema` prints, through one function, so
the JSON and the R registry cannot drift. Alias entries gain `base`, `enum`, `refine` (the keys
the schema uses: `type`, `enum`, `refine`) so a consumer can describe `Role` and `Age` too. Field
`type` is the declared type as the schema writes it (alias name kept), with `base` added when it
is an alias, so both the contract and its underlying shape are visible. `NULL` entries inside
`list()` are written explicitly (`hi = NULL`), because R drops them otherwise from `c()` but keeps
them in `list()`.

The literal is built with R-escaping through the existing `escape_r_string_content`.

### 3. `generator$sources`

`sources = "sha256:<hex>"`, where `<hex>` is the SHA-256 of this byte string: for each `.ty` file
of the project, in the order modules are resolved from `TypR/main.ty` (the order the build already
uses), `"<path relative to the project root with / separators>\n<byte length>\n<file bytes with
CRLF normalised to LF>\n"`. No absolute path, no timestamp, so two machines produce the same
value (contract RFC §10.2).

`sha256_file` in `download.rs` uses the `sha2` crate already; extract a `sha256_bytes` and reuse it.
If a source file cannot be read the build fails, as it does today, rather than writing an empty
hash.

`typr build --check` also compares `sources` and reports `sources changed` as a reason, which
the contract RFC §5 listed as an example message but 0.7.1 does not produce on a registry
difference alone.

### 4. Refinement errors

`refinement_check` builds `expected` from the refinement set instead of the literal
`"refinement"`. Use the text the compiler already prints for the refinement in type errors
(`>= 0`, `> 0 & <= 100`, `(0, 1]` is *not* used: it keeps the TypR form). The runtime helper
`typr_check_refinement` already takes `expected` and `actual`; only the string passed changes.

The message for an empty path drops the field wording:

| Path | Message prefix |
|---|---|
| `"id"` | `Validation failed for type User: field 'id'` (unchanged) |
| `""` | `Validation failed for type Age: value` (was `field ''`) |

`what()` in `Checker` takes the branch on `target.path.is_empty()`. Messages of field errors do not
change, so no existing test that matches on them breaks. Messages of bare-value validators were
introduced in 0.7.1 and have not been part of a stable release.

### Error messages

```
Validation failed for type Age: value -1 is out of bounds [0, Inf)
Coercion failed for type User: field 'age': cannot convert 3.5 to integer
Coercion failed for type User: field 'tags[2]': cannot convert "x" to integer
```

### Interaction with what already exists

- **Contract RFC:** this one completes §3 and §4 of it and does not revise anything it decided.
- **Decisions 0038/0039:** unchanged. Validation still checks the full type after conversion.
- **`typr schema`:** unchanged; it becomes the single source of the registry fields.
- **`typr build --check`:** the registry file now varies with the sources, so a source change is
  detected even when no other generated file changes.

## Verdict changes

No existing witness changes its verdict. Existing programs keep their emitted R except for the
registry file and `coerce_<Type>` functions of types using aliases of refined atoms. New
witnesses, `#@pending RFC-0000` until implemented:

```typr
#@witness RFC-0000-coerce-refined-alias
#@expect compiles
#@pending RFC-0000
type Age <- int & (>= 0);
#! coerce
@pub
type P <- list { age: Age };
# R side: coerce_P(list(age = 3))$age is identical to 3L;
#         coerce_P(list(age = 3.5)) signals typr_cannot_convert_error
```

```typr
#@witness RFC-0000-registry-fields
#@expect compiles
#@pending RFC-0000
@pub
type P <- list { a: int, b: char | na };
# R side: .typr_registry$P$fields$b$optional is TRUE; attr(.typr_registry,"generator")$sources
#         matches "^sha256:[0-9a-f]{64}$"
```

## Gradual typing

No effect on unannotated code. Fields whose type has no atomic base (generics, functions, tagged
unions) are still left unconverted and only checked for presence.

## Drawbacks

- **Registry grows.** Every `@pub` type's fields are in R as data, for packages that never read
  them. A large schema adds a few KB.
- **The registry shape becomes API.** `typrtools` and others will read `fields$<name>$type`,
  `base`, `enum`, `refine`. It mirrors the JSON schema, whose version is already managed
  (`schema_version`), so a change there is the same breaking change either way.
- **The hash needs a stable file order and normalisation.** A project that reorders `mod`
  declarations changes the hash although semantics are equal. That is acceptable: the point is
  detecting that regeneration may be needed.
- **Message change** for bare-value validators (`field ''` → `value`).

## Rationale and alternatives

- **Convert in `typrtools` when the compiler cannot.** Possible for aliases, but the contract RFC
  and `typrtools` RFC §9 both require the rules to live in the compiler.
- **Make `coerce_` resolve aliases at R run time** (`typr_resolve_base("Age")`). Needs a type
  table at run time. The compiler already knows the base at build time, so emit it there.
- **Registry fields as a JSON string** parsed by consumers. Needs a JSON parser (`jsonlite`) and
  a dependency in `typrtools`, and gives up the "registry is a plain R object" property of the
  contract RFC.
- **Hash of the generated R** instead of the `.ty` sources. Changes with compiler version, so
  cannot separate "sources changed" from "compiler changed", and the registry already records the
  compiler version separately.
- **Do nothing:** `typrtools::coerce()` is unusable on any record with a refined alias field, and
  `type_info()` stays empty.

## Prior art

- `vctrs::vec_cast` resolves to the underlying vector type before casting, and reports the
  offending index; the `tags[2]` path follows it.
- `typr schema` (decision 0040) is already the structured description; this RFC only exposes the
  same data on the R side.
- Lockfiles (`uvr.lock`, `renv.lock`) hash inputs, not outputs, for the same reason as §3.

## Unresolved questions

Settled by the maintainer (2026-12-03):

- **Element paths** are written `tags[2]`, in `path` and in messages. The contract RFC's open
  question gets the same answer.
- **`expected` for a refinement** is the TypR source form (`>= 0`, `> 0 & <= 100`), a string. The
  structured form stays available in the registry (`refine`).

During implementation:

- Whether `Exact(T)` and `Option`-like wrappers other than `| na` should also resolve to a base.
- Whether `typr_coerce_each` must also accept `list` input (JSON arrays read as lists).

## Future possibilities

- Registry entries for generic types, once they have a runtime shape.
- `typrtools::type_info()` rendering refinements and enums from `fields`.
- A `check_registry()` in `typrtools` comparing `sources` with the `.ty` files without the binary.

## Implementation checklist

- [ ] `coercion_base` in `validators.rs`; use it in `coerce_fields`; array and nested-record cases
- [ ] `typr_coerce_each` in `configs/src/std.R` (and the copy in `crates/typr-mcp/data/std.R`)
- [ ] `cases/NNNN-coerce-refined-alias/` covering `3` → `3L`, `3.5` → `cannot_convert`, `[Age]`
- [ ] `write_typr_registry`: fields, alias `base`/`enum`/`refine` from `export_schema`
- [ ] `sha256_bytes`, source hash in `generator$sources`, `typr build --check` reports it
- [ ] `refinement_check`: real `expected`; empty-path message wording
- [ ] Update the tests in `crates/typr-cli/tests/validators.rs` for the new `expected` string
- [ ] Decision entry for the registry shape (`typr decision add`)
- [ ] `typr syntax --write` if a lexeme changed (grammars are generated)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
