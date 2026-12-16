# 0197 — `r$:{ f = v }` emits invalid R

```typr
type Settings <- list { verbose: bool, level: int };
let s: Settings <- :{ verbose = true, level = 1 };
let quiet <- s$:{ verbose = false };
```

`typr check` accepts it, and `typr build` emits

```r
`quiet` <- s$list(verbose = FALSE |> as.Boolean()) |> as.Generic()
```

which R rejects (`$` takes a name, not a call).

## Ce qui DEVRAIT se passer

Per `rfcs/0000-record-field-update.md` (Q4, decided 2026-12-16), `r$:{ f = v }` is a checked
update: every field must exist in `r`'s type and each value must fit it. The result keeps `r`'s
type (`Settings` here). It is emitted as the shallow merge already used by the spread literal:

```r
quiet <- spread(s, list(verbose = FALSE ...))
```

## Où

- Typing: `crates/typr-core/src/processes/type_checking/dollar_access.rs:163`, the
  `(Type::Record, Lang::List)` arm. It only looks at `fields2[0]` and checks neither the field's
  existence nor the value's type (`a$:{ x = 1, y = 3 }` with `y: bool` passes).
- Emission: the transpiler handles `Op::Dollar` with a `Lang::List` right operand as a plain
  field access.

Related, same RFC: `r$::{ g = v }` (extension) does not parse yet; neither does `s$:{ ... }!;`.
