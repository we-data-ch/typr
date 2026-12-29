- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** 0.7.1 (branch `project-contracts`)
- **Start date:** 2026-12-29

# A function on a wider type counts as an interface method

## Summary

A function whose first parameter accepts a type counts as a method of that type when the compiler checks an interface. Today the first parameter must be that type itself.

## Motivation

A call and an interface check disagree:

```typr
type Frame <- df[#N]{ a: int };
type Wide <- interface { width: (Self) -> int };

let width <- fn(f: df[#N]{}): int { 1 };
let size <- fn(t: Wide@T): int { t.width() };

let f: Frame <- data_frame(a = [1, 2, 3]);
width(f);   # accepted: `Frame` is a subtype of `df[#N]{}`
size(f);    # refused: 'size' exists but none of its signature(s) accepts these arguments
```

The standard library declares `nrow` and `ncol` on `df[#N]{}`, so no data frame satisfies `interface { nrow: (Self) -> int, ncol: (Self) -> int }`. A `Tabular` interface is useless until each user writes `nrow` and `ncol` for each alias.

## Guide-level explanation

If `f(x)` is a valid call for a value `x` of type `A`, then `f` can be the method `f` of `A` in an interface. With this rule, the standard library can declare:

```typr
type Tabular <- interface { nrow: (Self) -> int, ncol: (Self) -> int };
```

and every typed data frame satisfies it.

## Reference-level explanation

- **Syntax.** No change.
- **Typing rules.** When no function of that name is declared on the type itself, the checker takes the functions whose first parameter is a wider type (`wider_method`, `interface_satisfaction.rs`).
  - Only records and data frames take part, on both sides. `Any`, bare generics, interfaces, unions, primitives and arrays do not: their runtime dispatch was not checked.
  - A function declared on the type itself takes precedence.
  - The narrowest first parameter wins. Two unrelated ones give no method.
  - Only the parameters of the wider type become `Self`. The return type stays, so a required `-> Self` is not satisfied.
- **Interaction with what already exists.** Records use width subtyping, so a function on `list { name: char }` becomes a method of every record that has a `name`. This affects every interface, not only `Tabular`.
- **Emitted R.** No change. The class vector of a narrower record or data frame already reaches the method of the wider one (checked for aliases, anonymous records, modules and data frames; cases 0272 and 0273).
- **Error messages.** No new message.

## Drawbacks

Satisfaction becomes less predictable: a type can satisfy an interface through a function written for another type.

## Alternatives

- **Keep the rule.** The user writes a method for each alias, which works today.
- **Declare `nrow` and `ncol` for each data frame alias in the compiler.** It fixes `Tabular` only.

## Unresolved questions

- Should primitives and unions take part (`f: (int | char) -> char` as a method of `int`)?
