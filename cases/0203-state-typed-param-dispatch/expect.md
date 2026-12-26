# state-typed-param-dispatch

## What should happen

```typr
let inc <- fn(c: State<int>): int { set(c, get(c) + 1); get(c) };
let s <- state(41000);
print(inc(s));
```

prints `41001`, then `reached end`.

## What happened

`typr check` accepted the program, but `typr run` failed:

```
Erreur dans UseMethod("inc", x) :
  pas de méthode pour 'inc' applicable pour un objet de classe "State"
```

The method was emitted as `inc.State0`. `State0` is the name of a generated alias. A state value
has class `State` (`state.default` in `configs/src/std.R`), or `c('State', 'Any', 'None')` when
the binding is annotated `State<int>`; it never has class `State0`, so annotating does not help.

A state captured by a closure works, because the function does not dispatch on it.

## Cause and fix

An opaque alias does not reduce, so `Context::get_class_unquoted` (`components/context/mod.rs`)
looked it up by type and found the auto-numbered alias `State0`. It now returns the alias name for
any opaque alias outside the `Foreign` family. `Var::display_type` (the method's name) and the
`--checked` assertions use the same function.

Limit: an opaque value that comes from an `@extern` without an annotation carries no TypR class
at all (`let e <- `new.env`();`), so it still does not dispatch. `let e: Env <- ...` does.

Related: `cases/0194-tag-typed-param-dispatch` (open), the same mismatch for tag types (`Tag0`).
