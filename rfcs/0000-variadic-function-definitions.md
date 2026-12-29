- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-29

# Variadic parameters in typed function definitions

## Summary

Typed function definitions may declare a final variadic parameter with the same `...: T` form
already accepted in function signatures. Calls use the existing variadic type-checking rules, and
the parameter is emitted as R's `...`.

## Motivation

Function signatures can already describe variadic parameters, but definitions cannot:

```typr
let f <- fn(x: Any, ...: Any): Any { x };
```

The compiler reports a syntax error even though callers can use variadic signatures such as
`@f: (x: Any, ...: Any) -> Any;`. This prevents defining a function that implements such a
signature.

## Guide-level explanation

Put `...: T` last in a typed function's parameter list:

```typr
let log <- fn(prefix: char, ...: Any): Empty {
  cat(prefix, ...)
};
```

As in an R function, `...` accepts zero or more trailing arguments. TypR checks each supplied
argument against `T`; the generated function uses R's ordinary `...` parameter.

For someone who knows R: this is the typed counterpart of `function(prefix, ...)`, with the
variadic arguments checked against one declared type.

## Reference-level explanation

### Syntax

The final parameter may be written `...: T`. It is not a named parameter and cannot have a
default value. It may appear at most once and only in the final position. No other syntax or
lexeme changes.

### Typing rules

The variadic parameter has the same semantics as a variadic parameter in an `@` function signature:
it accepts zero or more arguments, each checked against `T`. Existing arity checks and generic
inference apply. A non-final or repeated variadic parameter is rejected during parsing.

### Emitted R

```r
f <- function(x, ...) { ... }
```

No wrapper or runtime helper is introduced.

### Error messages

A variadic parameter that is not final is a syntax error at the parameter:

```
Syntax error: A variadic parameter must be the last parameter.
```

## Verdict changes

No existing witness covers variadic function definitions. `cases/0163-function-params-have-no-variadic/`
will lock the accepted syntax and generated behavior.

## Gradual typing

An explicitly typed variadic parameter checks every trailing argument against its declared type.
An untyped R function remains governed by RFC-0028.

## Drawbacks

- A function body may need to forward `...` to another R function, which can be less statically
  precise than an ordinary TypR call.
- Users must distinguish a final variadic parameter from an ordinary parameter named `...`.

## Rationale and alternatives

- **Keep variadics only in signatures.** This makes a signature impossible to implement in TypR and
  does not match R's established function syntax.
- **Allow variadics anywhere.** R's `...` is final, and allowing it in other positions would make
  argument matching ambiguous.
- **Do nothing.** Users can write an untyped R function, but then lose the argument checking that
  the typed signature provides.

## Prior art

R functions use a final `...` formal and forward it to other functions. TypR reuses that runtime
representation while checking the declared type of each argument.

## Unresolved questions

1. Should TypR support explicit forwarding of `...` from a typed function body, or is forwarding
   through an `R { ... }` block sufficient for the first implementation?

## Future possibilities

Support for naming or individually constraining variadic arguments is out of scope.

## Implementation checklist

- [ ] `cases/0163-function-params-have-no-variadic/` passes as a function definition
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
