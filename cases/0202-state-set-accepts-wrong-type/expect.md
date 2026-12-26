# state-set-accepts-wrong-type

## What should happen

```typr
let s: State<int> <- state(0);
set(s, "a");
```

`set` is declared `@set: (s: State<T>, value: T) -> Empty;` (`configs/std/state.ty`). The first
argument binds `T` to `int`, so `"a"` must be a type error.

## What happened

`typr check` accepted the program. `typr run` then failed in the runtime guard of `set.State`
(`configs/src/std.R`): `State type mismatch: expected integer/Integer/Any, got character/...`.
That guard is meant as defense in depth; the type checker is supposed to catch this first.

## Scope

The `T` nested in a generic alias does not constrain a bare `T` of the same signature. It is not
specific to `State`. Observed before the fix (typr 0.7.1):

| Signature | Call | Result |
|---|---|---|
| `(State<T>, T)` | `State<int>`, `"a"` | accepted (bug) |
| `(T, State<T>)` | `"a"`, `State<int>` | accepted (bug) |
| `(Cell<T>, T)`, `opaque Cell<T> <- Any` | `Cell<int>`, `"a"` | accepted (bug) |
| `(Box<T>, T)`, `type Box<T> <- list { v: T }` | `Box<int>`, `"a"` | accepted (bug) |
| `(State<T>, State<T>)` | `State<int>`, `State<char>` | rejected |
| `(T, T)` | `1`, `"a"` | rejected |
| `([#N, T], T)` | `[2, int]`, `"a"` | rejected |
| `(State<T>, (T) -> T)` (`update`) | `State<int>`, `(int) -> char` | rejected |

With `@rel: (s: State<T>, v: T) -> T;`, `rel(s, "a")` has type `"a"`: `T` follows the bare argument.

## Cause and fix

The direct match did see the conflict and rejected the call. The fallback
`try_named_generic_match` (`processes/type_checking/function_application.rs`) then accepted it:
`collect_named_generics` ignored the parameters of an alias, so only the bare `T` was bound.

`collect_named_generics` and `verify_named_generics` now walk the parameters of an alias, and the
aliases of a signature are read first, so that the bare `T` has to fit the one the cell declares.
