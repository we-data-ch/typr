- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** branch current (not yet released)
- **Start date:** 2026-12-04

# Array coercion that actually converts, and the element type of array fields in the registry

## Summary

Two defects left by `rfcs/0000-contract-follow-ups.md` (shipped in `typr 0.7.1`). (1)
`typr_coerce_each` checks every element but returns the original strings, so `coerce_<Type>` on an
array field of `int` fails validation after "converting". (2) An array field is written in
`.typr_registry` as `list(type = "array", optional = FALSE)`, without the element type that
`typr schema` has. A small third point rides along: `typr schema` prints an empty
`generator.sources`.

## Motivation

```typr
type Age <- int & (>= 0);
#! coerce
@pub
type Batch <- list { ages: [Age], note: char | na };
```

**1. Elements are not converted.**

```r
coerce_Batch(list(ages = c("1", "2"), note = "n"))
#> Error: Validation failed for type Batch: field 'ages' must be of class integer
#>   class: typr_wrong_class_error
coerce_Batch(list(ages = c("1", "x"), note = "n"))
#> Error: Coercion failed for type Batch: field 'ages[2]': cannot convert x to integer   # correct
```

`typr_coerce_each` in `configs/src/std.R`:

```r
elements <- typr_elements(x)               # c("1", "2"), a character vector
for (i in seq_along(elements)) {
  elements[[i]] <- helper(elements[[i]], type, element_path)   # 1L assigned into a character vector
}
```

Assigning `1L` into a character vector gives `"1"`. Every element is checked, so errors are right,
but the vector comes back as it went in. Then `as.Batch` validates the field as `integer` and fails.
The `skip()` in `typrtools`' `test-api.R` ("coerce() converts every element of an array") pins
this.

**2. The registry loses the element type.** `typr schema` describes the field as
`{"type":"array","of":{"type":"ref","name":"Age"}}`. The registry has `type = "array"` and nothing
else, so `typrtools::type_info("Batch")` can say "an array" but not of what, and a consumer cannot
tell `[Age]` from `[char]` without the binary.

**3. `typr schema` has an empty hash.** The JSON ends with
`"generator":{"compiler":"0.7.1","sources":"sha256:"}`, while the registry for the same build has
the real digest. The follow-ups RFC §3 meant both to carry it, and `schema_version` is absent from
this object.

## Guide-level explanation

```r
b <- coerce_Batch(list(ages = c("1", "2"), note = "n"))
b$ages                 #> c(1L, 2L)   (integer vector)

.typr_registry$Batch$fields$ages
#> list(type = "array", optional = FALSE,
#>      of = list(type = "Age", base = "int", refine = list(lo = 0L, lo_open = FALSE, hi = NULL, hi_open = FALSE)))
```

```bash
typr schema | jq .generator
#> { "compiler": "0.7.1", "schema_version": 2, "sources": "sha256:3639…" }
```

## Reference-level explanation

### 1. `typr_coerce_each`

Convert into a fresh vector built from the helper's results instead of assigning into the
input:

```r
typr_coerce_each <- function(x, helper, type = "", path = "") {
  if (is.null(x) || identical(x, NA)) return(x)
  if (is.data.frame(x)) return(x)
  elements <- as.list(typr_elements(x))
  for (i in seq_along(elements)) {
    elements[[i]] <- helper(elements[[i]], type, sprintf("%s[%d]", path, i))
  }
  if (length(elements) == 0L) return(x)
  unlist(elements, use.names = FALSE)
}
```

Properties:

- Every helper returns a length-1 atomic vector of one class (`integer`, `numeric` or `logical`),
  so `unlist` yields an atomic vector of that class. Names of the input are kept
  (`names(out) <- names(x)` when present), as `x` would have them.
- An empty array is returned as is (`character(0)` stays `character(0)`), matching
  `validate_` which accepts a zero-length array.
- Input given as a list (a JSON array read by a parser that does not simplify) is accepted: the
  `as.list` step handles both. The result is an atomic vector, which is what the validator expects
  (`typr_atomic`).
- The `NA` and `NULL` behaviour for elements is the helpers' own: `typr_coerce_int(NA)` is
  currently called only when `!is.na(x[1])` for the field, and inside the loop an `NA` element
  reaches the helper. The helpers must return `NA_integer_`/`NA_real_`/`NA` for an `NA` element
  (and `NA_integer_` for `NA_character_`), not fail; this is added to the three helpers if it is
  not already how they behave.

Mixed-class elements in a list (`list(1L, "2")`) convert element by element and unify to integer.

The error path is unchanged (`ages[2]`).

### 2. Registry `of`

`write_typr_registry` already writes each field from the schema object. Extend that conversion to
the `of` key: an R list with the same keys as a field (`type`, `base`, `enum`, `refine`,
and `of` for arrays of arrays), recursively. For a record element, `of` is
`list(type = "<Name>")`, since the record's own fields are in its registry entry. The element's
`na` is written as `optional` for consistency with fields.

For `ages: [Age]` the field becomes:

```r
ages = list(type = "array", optional = FALSE,
            of = list(type = "Age", optional = FALSE, base = "int",
                      refine = list(lo = 0L, lo_open = FALSE, hi = NULL, hi_open = FALSE)))
```

The conversion function is the one that produces the field entries today; it recurses on `of`,
so no second code path.

### 3. `typr schema` generator

Fill `generator.sources` with the same `sha256:<hex>` as the registry, and add
`"schema_version": 2`. Compute the hash once in the project and pass it to both writers. When
`typr schema` is run on a single file outside a project (`typr schema file.ty`), there is no
module list: hash that file alone with the same byte layout, so the value is deterministic
rather than empty.

### Error messages

None new.

### Interaction with what already exists

- `validate_<Type>` is unchanged, it already accepts integer vectors and whole doubles in
  arrays.
- The registry shape from the follow-ups RFC gains one optional key, `of`, on array fields.
  Consumers that ignore unknown keys are unaffected.

## Verdict changes

No existing witness changes. New, `#@pending RFC-0000` until implemented:

```typr
#@witness RFC-0000-array-coercion
#@expect compiles
#@pending RFC-0000
#! coerce
@pub
type B <- list { xs: [int] };
# R side: identical(coerce_B(list(xs = c("1", "2")))$xs, 1:2)
#         coerce_B(list(xs = character(0)))$xs is character(0)
#         coerce_B(list(xs = c("1", "x"))) signals typr_cannot_convert_error with path "xs[2]"
```

## Gradual typing

No effect on code that is not annotated. Arrays of types without an atomic base (records, tagged
unions) are not converted element-wise, only checked, as today.

## Drawbacks

- `unlist` drops attributes of the input other than names. Arrays carrying a class (factors,
  dates) are not a case the helpers handle either, and are left as they are before conversion.
- One more key in the registry. It mirrors the schema, so the cost is the lines of R.

## Rationale and alternatives

- **`vapply(elements, helper, integer(1))`.** Faster and typed, but the result type depends on the
  helper, which the generator would have to pass.
  `unlist` of length-1 results needs no extra argument, and the cost on
  validation-sized arrays is negligible.
- **Make the helpers vectorised** (`typr_coerce_int(c("1","2"))`). A larger change to three helpers
  and their error paths (which element failed), for no gain in output.
- **Leave arrays unconverted** and say so. The contract RFC already promises element-wise
  coercion, and `typrtools` would have to document a hole.
- **Leave `of` out** and let consumers read the JSON. This needs the binary, which the registry
  exists to avoid.

## Prior art

`vctrs::vec_cast` and `purrr::map_int` both build a new typed vector from element results rather
than assigning into the input; R's own `[[<-` on an atomic vector coerces the value to the
vector's type, which is the behaviour behind the defect.

## Unresolved questions

During implementation:

- Whether the three helpers already return typed `NA` for `NA` elements (see §1), or need a line
  each.
- Whether `of` should also carry `na` under that name instead of `optional`; the field keys use
  `optional`, so this RFC follows them.

## Future possibilities

- A vectorised fast path for large arrays, once there is a case where it matters.
- `typrtools::type_info()` printing `[Age = int (>= 0)]` for arrays, which this RFC makes possible.

## Implementation checklist

- [x] `typr_coerce_each` in `configs/src/std.R` and `crates/typr-mcp/data/std.R`
- [x] Typed `NA` handling in `typr_coerce_int`, `typr_coerce_num`, `typr_coerce_bool` if missing
- [x] `cases/0155-array-coercion/`: strings → integers, empty array, bad element path, list input
- [x] Registry writer: recurse on `of`
- [x] `typr schema`: `sources` and `schema_version` in `generator`, single-file hash
- [x] Tests in `crates/typr-cli/tests/validators.rs` for the above
- [x] `Implemented in:` filled in above
