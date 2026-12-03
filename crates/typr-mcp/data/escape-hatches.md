---
description: "Dropping out of TypR's type system to write raw R or JavaScript."
---

# Escape Hatches

This page covers the mechanisms for dropping out of TypR's type system to write raw R or JavaScript code.

<!-- truncate -->

## `extern` — typed R escape

```typr
extern (x: int, y: char) -> char r#"paste0(x, y)"#;   # raw R body, typed input/output
```

`extern` keeps a TypR-verified signature around an opaque R body. The compiler checks the types; the R code itself is emitted verbatim.

---

## Untyped R functions

```typr
let add <- function(x, y) { x + y };   # raw R function (RFunction), body captured as-is
```

Any `function(...)` expression is captured as an untyped R function — no type checking on the body.

---

## `R { }` blocks — raw R values

```typr
R {
  df |>
    dplyr::filter(x > 1) |>
    dplyr::mutate(z = y + 1)
}
```

`R { ... }` captures its body verbatim (balanced braces, like `function(...)`), and transpiles to a plain R block `{ ... }` — which already evaluates to the value of its last instruction, so no wrapper or call is emitted.

Use `R { ... }` only as a **last resort for the smallest unavoidable interop fragment** (dplyr NSE, formulas `~`, a package call with no typed signature yet). Keep a typed TypR signature around it, and convert inputs/outputs at the boundary. Before reaching for `R { ... }`, look for a typed TypR or `typr://stdlib` equivalent.

**Do not** wrap an entire function body in `R { ... }` when the logic can be written in TypR:

```typr
// Avoid: typed shell, untyped body
fn mean_pos(xs: [num]): num {
  R { mean(xs[xs > 0]) }
}

// Prefer: typed TypR body; use R { } only for the untyped fragment
fn mean_pos(xs: [num]): num {
  let pos <- xs |> filter(fn(x: num): bool { x > 0.0 });
  mean(pos)
}
```

---

## `JS { }` blocks

```typr noplayground
JS { /* ... */ }               # raw JavaScript block (JS target)
```

For targeting JavaScript output (when TypR compiles to JS).

---

## `Class(...)` — R class denotation

```typr noplayground
Class("data.frame", "tbl")    # denotes an existing R class (RClass)
```

Used to name existing R classes in the type system without constructing them.

---

## `@{ ... }@` — vectorial blocks

```typr
@{ 1 + x * 2 }@
```

Vectorial blocks are re-parsed as a sequence of TypR elements (literals, calls, variables) — **not** arbitrary R. This is different from `R { ... }`, which captures arbitrary R code.

---

## Comparison

| Form | Type-checked? | Use case |
|------|--------------|----------|
| `extern` | signature yes, body no | Typed interop with existing R functions |
| `function(...)` | no | Untyped R functions |
| `R { }` | no | Smallest unavoidable untyped fragment (NSE, formulas, missing typed binding); not a whole function body |
| `JS { }` | no | JavaScript target |
| `@{ }@` | partially (TypR elements only) | Lightweight vectorial expressions |
| `Class(...)` | naming only | Referencing existing R classes |
