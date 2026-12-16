- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** —
- **Start date:** 2026-12-04

# Complete and accurate `base`/`utils` stdlib signatures for pure-TypR R packages

## Summary

Writing a pure-TypR R package without `R { }` blocks (demonstrated by `typrtools` in `main.ty`) currently forces an author or AI agent to manually declare **52** base R functions at the top of the file (lines 7–58 of `main.ty`). Testing each declaration individually against `typr 0.7.1` and `typr://stdlib` shows that **30 of those 52 declarations are strictly required** for `typr check` to pass today, due to four distinct gaps:

1. **MCP/doc vs compiler mismatch:** `typr://stdlib` documents `identical`, `anyNA`, and `nzchar` as returning `bool`, yet the compiler infers `any` (`T005: Return type mismatch: expected bool, got any`), even on `nzchar("a")` or `identical(a, b)`.
2. **Overly narrow signatures:** existing stdlib signatures reject standard R call patterns (`stop` with condition objects from `structure()`, `system2` with boolean `stdout`/`stderr`, `sys_which` with a scalar `char`, `is_infinite` on `Any`/`T`, `tail` on `Any`, `setwd` on `Any`, `anyNA`/`nzchar` on `T`/`Any`).
3. **Missing core `base`/`utils` functions and indexing operators:** `[[`, `[[<-`, `[`, `structure`, `warning`, `paste`, `paste0`, `isTRUE`, `is_environment`, `dir_exists`, `suppressWarnings`, `do.call`, `data.frame`, `parent.frame`, `isNamespace`, `requireNamespace`, `loadedNamespaces`, and several others are absent from `typr://stdlib`.
4. **Dotted R names vs underscore aliases:** R's dotted names (`` `is.null` ``, `` `is.character` ``, `` `is.infinite` ``, `` `as.integer` ``, `` `as.character` ``, `` `Sys.which` ``, `` `dir.exists` ``) are rejected when called directly, even where snake_case aliases (`is_null`, `is_character`, `as_integer`, `as_character`) exist in `typr://stdlib`, and single vs double underscore naming (`file__exists`/`dir__create` vs `file_copy`/`dir_create`, `as__character` vs `as_character`) is inconsistent.

## Motivation

`typrtools` (`main.ty`, 518 lines) is written in pure TypR with zero `R { }` escape blocks, implementing package registry lookup, validation/coercion dispatch, S3 printing, and CLI invocation (`typr`). To make it type-check under `typr 0.7.1`, lines 7–58 must declare 52 signatures manually:

```typr
@`is.null`: (Any) -> bool;
@`is.character`: (Any) -> bool;
@`is.environment`: (Any) -> bool;
@`is.infinite`: (Any) -> bool;
...
@stop: (Any) -> Empty;
@warning: (Any, `call.` : bool) -> Empty;
@structure: (Any, class: Any) -> Any;
...
@`[[`: (Any, Any) -> Any;
@`[[<-`: (Any, Any, Any) -> Any;
@`[`: (...Any) -> Any;
...
@extern base::loadedNamespaces: () -> [char];
@`parent.frame`: () -> Any;
@`do.call`: (Any, Any) -> Any;
@`data.frame`: (...Any) -> Any;
@`dir.exists`: (Any) -> bool;
@extern base::setwd: (Any) -> Any;
@system2: (Any, Any, Any, Any, Any) -> Any;
@`suppressWarnings`: (Any) -> Any;
@`Sys.which`: (Any) -> Any;
@tail: (Any, Any) -> Any;
```

Removing lines 7–58 causes `typr check` to fail on **30** declarations. The concrete failure modes observed in `typr 0.7.1` are:

### 1. `typr://stdlib` advertises signatures that the compiler does not honour

`typr://stdlib` lists:
- `identical (a: any, b: any) -> bool`
- `anyNA (a: [#N, T]) -> bool`
- `nzchar (a: char) -> bool`

Yet in `typr 0.7.1`, calling any of these three without a local `@...` override infers `any` as the return type (`T005`):

```typr
let c_identical <- fn(x: Any, y: Any): bool { identical(x, y) };
// T005: Return type mismatch: expected bool, got any

let c_nzchar <- fn(x: char): bool { nzchar(x) };
// T005: Return type mismatch: expected bool, got any

let c_anyNA <- fn(x: Any): bool { anyNA(x) };
// T005: Return type mismatch: expected bool, got any
```

In `main.ty`, this breaks `check_type_arg` (line 150), `caller_entry` (line 167), `with_base` (line 363), and `binary_or_abort` (line 451) unless `@identical`, `@anyNA`, and `@nzchar` are re-declared.

### 2. Existing signatures are too narrow for idiomatic R interop

Several functions in `typr://stdlib` have a single strict signature that rejects valid R calls used in `main.ty`:

- **`stop`:** `typr://stdlib` has `(a: char) -> Empty`. In R, structured error handling passes a condition object:
  ```typr
  stop(structure(list(message = msg, call = NULL, type = type), class = ...))
  // T042: No signature of 'stop' matches this call with (any); available: (char) -> Empty
  ```
- **`system2`:** `typr://stdlib` has `(a: char, b: [#N, char], c: char, d: char, e: char) -> char` and a 6-arg overload `(..., c: any, d: any, e: [#M, char], f: num) -> any`. In R (and `main.ty` line 469), `stdout = TRUE` and `stderr = TRUE` are booleans, and `args` may be `Any`:
  ```typr
  system2(typr, args, true, true, "")
  // T042: No signature of 'system2' matches this call with (char, any, true, true, "");
  //       available: (char, [#N, char], char, char, char) -> char
  ```
- **`sys_which`:** `typr://stdlib` has `([#N, char]) -> [#N, char]`. Passing a scalar string `"typr"` (line 458) fails:
  ```typr
  sys_which("typr")
  // T042: No signature of 'sys_which' matches this call with ("typr");
  //       available: ([#N, char]) -> [#N, char]
  ```
- **`is_infinite`:** `typr://stdlib` has `(a: num) -> bool`, unlike `is_null`, `is_character`, `is_na`, `is_numeric`, `is_logical`, which all accept `a: any`. In `main.ty` line 350 (`bound_text(v: T, ...)`), `v` is generic/dynamic:
  ```typr
  let bound_text <- fn(v: T): bool { is_infinite(v) };
  // T042: No signature of 'is_infinite' matches this call with (__RIGID_0); available: (num) -> bool
  ```
- **`tail` and `setwd`:** `typr://stdlib` has `tail(a: [#N, T], b: int) -> [#M, T]` and `setwd(a: char) -> char`. In `main.ty`, `tail(res[["output"]], 1)` (line 488) and `setwd(path)` (lines 468, 470) operate on `Any` / `T` values extracted from lists (`T015` / `T042`).

### 3. Missing core `base` / `utils` functions and indexing operators

The following functions/operators are used in `main.ty` and are absent from `typr://stdlib`, causing `typr check` to reject the code (either `T015`/`T042` not defined in scope, or `T005` because an undeclared function defaults to returning `any` when `bool`/`char`/`Empty` is expected):

- **Indexing:** `` `[[` ``, `` `[[<-` ``, `` `[` `` (lines 29–31; used throughout `main.ty` for list/data.frame field access and mutation).
- **Strings & messages:** `paste0`, `paste`, `warning` (lines 18, 23, 24).
- **Conditions & attributes:** `structure`, `suppressWarnings` (lines 19, 54).
- **Predicates & environment/namespace inspection:** `` `is.environment` ``, `isTRUE`, `isNamespace`, `requireNamespace`, `loadedNamespaces`, `` `parent.frame` `` (lines 9, 13, 39, 41, 42, 45).
- **Data frames, invocation & filesystem:** `` `do.call` ``, `` `data.frame` ``, `` `dir.exists` `` (lines 47, 49, 51).

### 4. Dotted R names vs inconsistent underscore aliases

`typr://stdlib` translates some R dotted names with single underscores (`is_null`, `is_character`, `as_integer`, `as_character`, `sys_which`, `file_copy`, `dir_create`) and others with double underscores (`as__character`, `file__exists`, `dir__create`), while `dir_exists` is missing entirely. Meanwhile, backticked native R names such as `` `is.null` ``, `` `is.character` ``, `` `as.integer` ``, `` `as.character` ``, and `` `Sys.which` `` are rejected as undefined (`Function ... not defined in this scope`) unless manually declared with `@`.

Additionally, 13 other undeclared functions in `main.ty` (`length`, `message`, `invisible`, `unname`, `get0`, `attr`, `asNamespace`, `getNamespaceName`, `topenv`, `globalenv`, `lapply`, `rbind`, `getOption`) only compile without their `@` declarations today because their call sites happen to accept `Any` — for example, `length(x)` currently infers `any` rather than `int` (`let f <- fn(x: Any): int { length(x) };` fails with `T005`), masking missing stdlib coverage.

## Guide-level explanation

With the changes in this RFC, `typrtools` (`main.ty`) and similar pure-TypR packages can call standard `base` and `utils` R functions directly without maintaining a 50-line `@` / `@extern` header:

```typr
let abort_typrtools <- fn(msg: char, cls: Any, type: Any): Empty {
  stop(structure(list(message = msg, call = NULL, type = type),
                 class = append(cls, c("typrtools_error", "error", "condition"))))
};

let check_type_arg <- fn(type: T): Any {
  if (is_character(type) && (length(type) == 1) && !anyNA(type) && nzchar(type)) {
    NULL
  } else {
    abort_typrtools("`type` must be a single type name", "typrtools_bad_argument", NULL)
  }
};

let run_in <- fn(args: T, path: Any, typr: Any): Any {
  let old <- setwd(path);
  let out <- suppressWarnings(system2(typr, args, true, true, ""));
  setwd(old);
  list(status = as_integer(or_else(attr(out, "status"), 0)), output = as_character(out))
};
```

- Existing strict types remain the first/primary overloads (`stop(char)`, `is_infinite(num)`, `sys_which([#N, char])`, `tail([#N, T], int)`), so typed TypR code keeps full static precision.
- `Any`-accepting overloads and missing `base`/`utils` bindings are present in `configs/std/*.ty` and exposed identically by both the compiler and `typr://stdlib`.
- Native dotted R names (`` `is.null` ``, `` `as.integer` ``, `` `Sys.which` ``, etc.) resolve to the same signatures as their snake_case stdlib counterparts.

## Reference-level explanation

### 1. Reconcile compiler stdlib `.bin` / built-in registry with `configs/std/*.ty`

Audit and rebuild the compiled stdlib (`typr std`) so every signature listed in `typr://stdlib` is actually active during type-checking:
- Fix `identical: (any, any) -> bool`, `anyNA: (any) -> bool` (in addition to `([#N, T]) -> bool`), and `nzchar: (char) -> bool` + `(any) -> bool` so their return type is `bool`, not `any`.
- Ensure `typr://stdlib` and the compiler read from the exact same source of truth (`configs/std/*.ty`).

### 2. Add `Any` / scalar overloads for interop-sensitive functions

Keep existing precise signatures as primary overloads, and add fallback overloads where R legitimately accepts dynamic/scalar inputs:

| Function | Existing signature(s) | Added overload(s) |
|---|---|---|
| `stop` | `(char) -> Empty` | `(any) -> Empty` (supports R condition objects from `structure()`) |
| `warning` | *(missing)* | `(...any) -> Empty` (supports named args like `` `call.` = false ``) |
| `setwd` | `(char) -> char` | `(any) -> any` |
| `system2` | `(char, [#N, char], char, char, char) -> char`, 6-arg | `(any, any, any, any, any) -> any` (supports `stdout`/`stderr = true` and dynamic `args`) |
| `sys_which` | `([#N, char]) -> [#N, char]` | `(char) -> char`, `(any) -> any` |
| `tail` | `([#N, T], int) -> [#M, T]` | `(any, int) -> any`, `(any, any) -> any` |
| `head` | `([#N, T], int) -> [#M, T]` | `(any, int) -> any`, `(any, any) -> any` |
| `is_infinite` | `(num) -> bool` | `(any) -> bool` (consistent with `is_null`, `is_na`, `is_character`, `is_numeric`) |
| `nzchar` | `(char) -> bool` | `(any) -> bool` |
| `anyNA` | `([#N, T]) -> bool` | `(any) -> bool` |

### 3. Add missing `base` and `utils` signatures

Add the following declarations to `configs/std/base.ty` and `configs/std/utils.ty`:

- **Indexing operators** (built-in / `base.ty`):
  - `` `[[` ``: `(any, any) -> any` (when not statically resolved on a typed record/tuple)
  - `` `[[<-` ``: `(any, any, any) -> any`
  - `` `[` ``: `(...any) -> any`
- **Strings, lists & attributes (`base.ty`):**
  - `paste0`: `(...any) -> char`
  - `paste`: `(...any) -> char`
  - `structure`: `(...any) -> any`
  - `length`: `(any) -> int`
  - `message`: `(...any) -> Empty`
  - `invisible`: `(any) -> any`
  - `unname`: `(any) -> any`
  - `attr`: `(any, char) -> any`
  - `suppressWarnings`: `(any) -> any`
  - `do_call` / `` `do.call` ``: `(any, any) -> any`
  - `lapply`: `(any, any) -> any`
  - `vapply`: `(...any) -> any`
  - `data_frame` / `` `data.frame` ``: `(...any) -> any`
  - `rbind`: `(...any) -> any`
- **Predicates, environments & namespaces (`base.ty`):**
  - `isTRUE`: `(any) -> bool`
  - `is_environment` / `` `is.environment` ``: `(any) -> bool`
  - `dir_exists` / `` `dir.exists` ``: `(any) -> bool`
  - `isNamespace`: `(any) -> bool`
  - `requireNamespace`: `(...any) -> bool`
  - `loadedNamespaces`: `() -> [#N, char]`
  - `asNamespace`: `(any) -> any`
  - `getNamespaceName`: `(any) -> char`
  - `topenv`: `(any) -> any`
  - `globalenv`: `() -> any`
  - `parent_frame` / `` `parent.frame` ``: `() -> any`
  - `get0`: `(...any) -> any`
  - `getOption`: `(char) -> any`

### 4. Consistent mapping for dotted R names

When a function in `configs/std/*.ty` corresponds to a dotted R function:
- Register the native R name (e.g., `` `is.null` ``, `` `is.character` ``, `` `is.environment` ``, `` `is.infinite` ``, `` `is.na` ``, `` `as.integer` ``, `` `as.character` ``, `` `dir.exists` ``, `` `Sys.which` ``, `` `parent.frame` ``, `` `do.call` ``, `` `data.frame` ``) as an alias in the stdlib lookup table pointing to the same signature(s) as the snake_case name (`is_null`, `is_character`, etc.), without requiring separate `@` declarations.
- Normalize double-underscore aliases (`file__exists`, `dir__create`, `as__character`) by keeping them as deprecated/compatibility aliases alongside single-underscore canonical names (`file_exists`, `dir_create`, `as_character`).

### Error messages

No new error codes. Existing `T005`, `T015`, and `T042` diagnostics cease firing on the supported calls listed above.

### Interaction with what already exists

- Functions with existing typed signatures (`tail`, `head`, `setwd`, `system2`, `sys_which`, `stop`, `is_infinite`, `nzchar`, `anyNA`) keep their narrow typed overloads first so typed calls still infer precise return types (e.g., `sys_which(c("a", "b"))` still returns `[#N, char]`, `tail(c(1, 2, 3), 1)` still returns `[#M, int]`).
- Functions that were previously undeclared and silently returned `any` (e.g., `length`, `getNamespaceName`, `loadedNamespaces`, `paste0`, `paste`) now return `int`, `char`, `[#N, char]`, etc.

## Verdict changes

New witnesses (`#@pending RFC-0000`; all 5 verified with the `witness` tool as `PENDING` under `typr 0.7.1`):

```typr
#@witness RFC-0000-stdlib-predicates-bool
#@expect compiles
#@pending RFC-0000
let f <- fn(a: Any, b: Any, s: char): bool {
  identical(a, b) && anyNA(a) && nzchar(s) && nzchar(a) && isTRUE(a)
};
```

```typr
#@witness RFC-0000-stdlib-conditions
#@expect compiles
#@pending RFC-0000
let abort_err <- fn(msg: char, cls: Any): Empty {
  stop(structure(list(message = msg, call = NULL), class = cls))
};
let warn_msg <- fn(msg: char): Empty {
  warning(msg, `call.` = false)
};
```

```typr
#@witness RFC-0000-stdlib-strings-and-sys
#@expect compiles
#@pending RFC-0000
let run_cmd <- fn(path: Any, args: Any): Any {
  let bin <- sys_which("typr");
  let old <- setwd(path);
  let out <- suppressWarnings(system2(bin, args, true, true, ""));
  setwd(old);
  paste0(paste(out, collapse = "\n"), "")
};
```

```typr
#@witness RFC-0000-stdlib-indexing-and-meta
#@expect compiles
#@pending RFC-0000
let inspect_ns <- fn(pkg: char, x: Any): Any {
  let ok <- requireNamespace(pkg, quietly = true);
  let nss <- loadedNamespaces();
  let env <- parent.frame();
  let last <- tail(x[["output"]], 1);
  if (ok && isNamespace(env)) { `do.call`(c, list(nss, last)) } else { `data.frame`(a = nss) }
};
```

```typr
#@witness RFC-0000-stdlib-predicates-and-paste
#@expect compiles
#@pending RFC-0000
let check_val <- fn(v: Any, p: Any): bool {
  `is.null`(v) || is_infinite(v) || `is.environment`(v) || `dir.exists`(p)
};
let fmt <- fn(a: Any, b: Any): char {
  paste0(paste(a, collapse = ","), b)
};
```

| Witness | Today (0.7.1) | After RFC-0000 | Notes |
|---|---|---|---|
| `RFC-0000-stdlib-predicates-bool` | rejects `T042` `T005` | compiles | `identical`, `anyNA`, `nzchar`, `isTRUE` return `bool` |
| `RFC-0000-stdlib-conditions` | rejects `T015` `T042` `T005` | compiles | `stop(any)`, `structure`, `warning` |
| `RFC-0000-stdlib-strings-and-sys` | rejects `T042` | compiles | `sys_which(char)`, `setwd(any)`, `system2` with bools, `suppressWarnings`, `paste0`/`paste` |
| `RFC-0000-stdlib-indexing-and-meta` | rejects `T004` `T015` `T042` `T010` | compiles | `[[`, `tail(any, int)`, `requireNamespace`, `loadedNamespaces`, `parent.frame`, `isNamespace`, `do.call`, `data.frame` |
| `RFC-0000-stdlib-predicates-and-paste` | rejects `T015` `T042` `T005` | compiles | Dotted R aliases + `is_infinite(any)` + `paste0`/`paste` returning `char` |

**Potential changes to existing witnesses:** any existing negative witness asserting that `stop(123)`, `setwd(123)`, `is_infinite("x")`, `tail(123, 1)`, or `sys_which("ls")` fails with `T042`/`T015` would flip from `rejects` to `compiles` once `Any` fallback overloads are added (and must be reviewed/superseded if present in `spec/witnesses/`).

## Gradual typing

This RFC directly improves TypR's gradual-typing boundary with R: code holding `Any` values (e.g., results of `get0`, `attr`, `system2`, or dynamic registries) can pass them to standard R helpers without dropping into `R { }` blocks or manually copying `@` declarations into every file, while statically typed calls keep their narrow return types via overload resolution.

## Drawbacks

- Adding `(any) -> ...` fallback overloads to functions like `stop`, `setwd`, `is_infinite`, and `tail` means passing a wrong primitive type (e.g., `setwd(42)` or `is_infinite("abc")`) is no longer caught statically at compile time.
- Supporting both dotted R names and snake_case aliases increases the surface of the stdlib symbol table and requires keeping `typr://stdlib` clear about canonical names vs aliases.

## Rationale and alternatives

- **Keep requiring local `@` declarations in user files.** Forces every pure-TypR R package to duplicate 30–50 lines of `@` boilerplate and leads agents to distrust `typr://stdlib` when documented signatures (`identical`, `nzchar`, `anyNA`) do not match compiler behaviour.
- **Require `R { ... }` blocks for R interop.** Violates TypR's own MCP guidance ("do not wrap a whole function body in `R { ... }` when typed TypR or `typr://stdlib` can express it") and loses static checking around the rest of the function.
- **Only fix `identical`/`anyNA`/`nzchar` and add missing functions without `Any` fallbacks.** Would leave `stop(structure(...))`, `system2(..., true, true, "")`, `tail(x[["output"]], 1)`, `is_infinite(v)`, `setwd(path)`, and `sys_which("typr")` broken in `typrtools/TypR/main.ty`.

## Prior art

- `configs/std/base.ty` already uses `(a: any) -> bool` for `is_null`, `is_character`, `is_integer`, `is_logical`, `is_na`, `is_numeric`, and `(a: any) -> int` / `(a: any) -> char` for `as_integer` / `as_character`. Extending the same pattern to `is_infinite` and `is_environment` makes the predicate family uniform.
- `configs/std/base.ty` already provides multiple overloads for `nrow`, `ncol`, `dim`, `names`, `colSums`, `complete_cases` — pairing typed `DataFrame` / `[#M, [#N, num]]` overloads with an `any` fallback.

## Unresolved questions

- **Variadic/named arguments:** `structure`, `data.frame`, `warning`, `requireNamespace`, `get0`, and `do.call` take optional named arguments (`class =`, `quietly =`, `call. =`, `envir =`, `stringsAsFactors =`). Should TypR type these via `...any` in `configs/std/*.ty` (as `cat` already does) or via named optional parameters where the arity is fixed?
- **Overload precedence for `Any` vs typed signatures:** Verify that adding `(any) -> any` on `tail`, `setwd`, `sys_which`, and `system2` never shadows the narrower typed overloads (`([#N, T], int) -> [#M, T]`, `(char) -> char`, `([#N, char]) -> [#N, char]`) during type inference.
- **Scope of dotted aliases:** Should all dotted R functions in `base`/`utils`/`stats` automatically register their dotted form alongside snake_case, or only an explicit list in `configs/std/*.ty`?

## Future possibilities

- Auto-generate `crates/typr-mcp` stdlib docs directly from the exact compiled `.bin` symbol table so `typr://stdlib` can never drift from what `typr check` accepts.
- Add typed record/list indexing so `x[["field"]]` on a known record `list { output: [char] }` preserves `[char]` instead of degrading to `Any` (which would also eliminate the need for `tail(any, int)` in many cases).

## Implementation checklist

- [ ] Reconcile `identical`, `anyNA`, and `nzchar` between `configs/std/base.ty`, the compiled stdlib `.bin`, and `typr://stdlib`
- [ ] Add `Any` / scalar fallback overloads for `stop`, `setwd`, `system2`, `sys_which`, `tail`, `head`, `is_infinite`, `nzchar`, `anyNA`
- [ ] Add missing `base` / `utils` signatures and `[[`, `[[<-`, `[` operators to `configs/std/*.ty`
- [ ] Register dotted R name aliases (`` `is.null` ``, `` `as.integer` ``, `` `dir.exists` ``, `` `Sys.which` ``, etc.) and unify `_` vs `__` naming
- [ ] Regenerate stdlib `.bin` and `typr://stdlib` docs (`typr std` / `typr std doc`)
- [ ] Add regression tests / cases derived from `typrtools/TypR/main.ty` (lines 7–58 removed) and verify all 5 witnesses above pass
