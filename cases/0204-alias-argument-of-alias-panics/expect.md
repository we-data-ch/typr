# alias-argument-of-alias-panics

## What should happen

An alias can take another alias as its type argument (`State<Shape>`, `Option<Shape>`,
`State<Option<int>>`) in the annotation of a `let`. `typr check` accepts the program.

## What happened

```
thread 'main' panicked at crates/typr-core/src/components/type/mod.rs:
The type element Alias("Shape", [], false, ...) is not yet implemented
```

## Cause and fix

Turning the annotation into a `Var` reads the position of its first type argument through
`From<Type> for HelpData`, which listed some variants of `Type` and panicked on the others:
`Alias`, `Tuple`, `Interface`, `Refined`... It now delegates to `Type::get_help_data`, whose
match is exhaustive, so a new variant is a compile error instead of a panic.

## Not covered

`let o: Option<int> <- .Some(1);` type-checks, then fails at run time because `as.Option` is not
generated. This is a separate bug that predates the fix; this case only runs `typr check`.
