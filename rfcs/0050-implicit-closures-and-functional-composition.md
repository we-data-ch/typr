- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-31

# Implicit closures and functional composition

## Summary

TypR gains concise closures with two forms: an implicit form whose parameters are
inferred from the lowercase identifiers `a` through `z` used in the body, and an
explicit single-expression form whose parameters may be named and annotated.
Both forms are normalized to the existing function representation, retain normal
closure capture, and can be used anywhere a function is expected. The existing
block-bodied `fn` form remains available for multi-statement functions.

## Motivation

Small functions currently require a full parameter declaration even when their
shape is apparent from the expression:

```typr
let add <- fn(a: int, b: int): int { a + b };
let square <- fn(a: int): int { a * a };
```

The proposed form makes these transformations concise while keeping the type
checker in charge of the resulting function type:

```typr
let add <- { a + b };
let square <- { a * a };
let is_positive <- { a > 0 };
```

The feature is intended to make short transformations easier to compose, not to
replace the descriptive `fn` form where a function needs local statements,
explicit control flow, or a complete declaration.

## Guide-level explanation

### Implicit closures

An implicit closure is a braced expression. Every lowercase single-letter
identifier from `a` through `z` that occurs in the expression is an implicit
parameter. Parameters are ordered alphabetically and repeated identifiers name
the same parameter.

```typr
let add <- { a + b };       # (a, b) -> an inferred result type
let pick <- { a };          # (a) -> the type of a
let same <- { a == a };     # one parameter, not two
let combine <- { a + c };   # parameters are (a, c)
```

The closure's parameter types, return type, and operation constraints are
inferred from its body. A closure that refers to a name other than an implicit
parameter captures that name from its surrounding environment:

```typr
let minimum_age <- 18;
let is_adult <- { a >= minimum_age };
```

Here `a` is a parameter and `minimum_age` is captured. A single letter is never
captured: inside a closure it is always a parameter, even when the enclosing
scope has a variable of that name.

```typr
let a <- 100;               # warning: `a` is reserved for closure parameters
let add <- { a + b };       # (a, b): the outer `a` is not used
add(1, 2);                  # 3
```

Captures use TypR's
existing closure semantics; this RFC does not change whether captured values are
represented by value or reference.

### Explicit closures

An explicit closure names its parameters and contains exactly one expression:

```typr
let add <- \\(a, b) a + b;
let multiply <- \\(left: int, right: int) left * right;
let calculate <- \\(value: int) value * 2;
```

Parameter annotations are optional individually where the existing inference
rules can supply the missing information. The return type is inferred unless a
future extension explicitly adds a return annotation to this form.

### Existing named functions

The existing form remains the escape hatch for a multi-expression body:

```typr
let calculate <- fn(value: int, factor: int): int {
    let result <- value * factor;
    result
};
```

An implicit or explicit closure is a first-class function. It is independent of
the pipe and composition operators, although it can be passed to either:

```typr
let double <- { a * 2 };
let increment <- { a + 1 };
let transform <- double >> increment;

let process <- { a |> trim |> tolower };
```

The precise typing of `>>` and `|>` remains their existing responsibility.

## Reference-level explanation

### Syntax

The parser accepts the following new forms:

```text
{ expression }
\\(parameter, ...) expression
```

The implicit form contains one expression and has no parameter list. The
explicit form contains a comma-separated parameter list, with the same parameter
syntax and annotation rules as `fn`, followed by one expression. Neither form
accepts a statement list, local declarations, or an independent block body.

The implementation must add or update the corresponding entries in the syntax
manifest and regenerate the grammar with `typr syntax --write` if the lexemes
change. The exact token spelling for the backslash form must be confirmed
against the current manifest before implementation; this RFC treats `\\(` as the
proposed spelling rather than an already accepted token.

### Lowercase implicit-parameter names

Inside an implicit closure, the identifiers `a` through `z` are always
parameters. An enclosing binding with the same name, whether a variable or a
parameter of `fn`, is never captured. The meaning of a closure therefore depends
only on its own text.

Outside closures these names stay usable. Binding one with `let` or `for` gives
warning S027, which does not fail the build. Declaring one as a parameter of
`fn` or of an explicit closure gives no warning. Names bound inside the closure
itself, by a nested `\\(a)` or by a `match` pattern, keep their local meaning.

Braces that delimit a body are not closures: `fn` bodies, `if`/`else` branches,
loops, `match` branches and the body of `\\(...)`.

Uppercase identifiers are not affected by this reservation. Names such as
`minimum_age` remain ordinary names and can be captured.

This rule is consistent with the existing parser decision that lowercase names
are not type names and that lowercase identifiers are reserved rather than
silently reinterpreted as types (decision 0037).

### Normalized representation

Closure lowering happens before type checking:

1. Parse the closure form.
2. For an implicit closure, collect the used identifiers in `a` through `z`.
3. Sort those identifiers alphabetically and create one parameter for each.
4. Resolve all remaining free identifiers as captures using the enclosing scope.
5. Lower implicit and explicit closures to the same normalized function AST.
6. Run the existing type inference and function type checking on that AST.
7. Transpile the normalized function using the existing closure emission path.

The lowering must not treat identifiers introduced by nested closures as
parameters of an outer closure. Each closure resolves its own implicit
parameters and captures according to its own lexical scope.

### Typing rules

An implicit closure has one parameter for each distinct implicit identifier that
occurs in its body. The order is lexical-name order, not order of occurrence:

```typr
let f <- { c + a };
```

has the conceptual parameter order `(a, c)`.

Parameter and return types are inferred with the existing unification and
operation rules. Interface or other operation constraints are recorded only if
the existing type checker can express them. This RFC does not introduce a new
constraint language.

The function type of a closure must use the existing function representation and
therefore remain subject to the accepted function-subtyping policy. In
particular, this RFC does not strengthen function subtyping, change parameter
variance, or add special closure subtyping; decision 0033 remains in force.

The following are rejected during parsing or type checking as indicated:

- a closure body containing more than one expression or a local declaration;
- an explicit closure with a malformed parameter list;
- a closure whose inferred operations cannot be unified under the existing type
  rules.

### Capture and nesting

Captures do not become parameters and do not affect implicit-parameter ordering:

```typr
let limit <- 100;
let validate <- { a > 0 && a < limit };
```

The conceptual signature has one parameter, `a`; `limit` is an environment
capture. Nested closures apply the same rule independently:

```typr
let make_adder <- fn(step: int): (int) -> int {
    { a + step }
};
```

The inner closure has parameter `a` and captures `step`. With `fn(n: int)` and
`{ a + n }`, `n` would be a second parameter instead. Typing this example needs
the inference of `0051-operator-interfaces.md`.

### Emitted R

The normalized closure is emitted through the existing function emission path.
No runtime library or closure helper is introduced. For example, the following
source should emit readable plain R equivalent to the existing named function:

```typr
let double <- { a * 2 };
```

```r
double <- function(a) {
  a * 2
}
```

For a capture, the generated R closure keeps the captured binding in the normal
R lexical environment:

```typr
let factor <- 2;
let scale <- { a * factor };
```

```r
factor <- 2
scale <- function(a) {
  a * factor
}
```

The exact formatting follows the existing transpiler. No S3 dispatch or
generic-function stub is generated solely because a closure is implicit.

### Error messages

The implementation should report the single-expression restriction directly:

```text
Closure body must contain exactly one expression; use `fn` for a block body
```

An explicit closure with an invalid parameter list should use the parser's
normal parameter-list diagnostic. An inference failure should retain the
existing type error and point at the operation in the closure body, rather than
reporting an opaque "closure" error.

## Verdict changes

This RFC introduces new language witnesses; it does not change the verdict of
an existing witness at proposal time.

The following witnesses should be added under `spec/witnesses/` when the RFC is
accepted and moved to the implementation gate:

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let add <- { a + b };
let result <- add(1, 2);
```

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let limit <- 10;
let valid <- { a < limit };
```

```typr
#@witness RFC-0000
#@expect rejects
#@pending RFC-0000
let invalid <- { let result <- a + 1; result };
```

The implementation must also add a `cases/NNNN-.../` entry before the change is
merged, as required by the project ledger.

## Gradual typing

Implicit parameters are inferred rather than forced to an explicit annotation.
If the body provides only operations whose types cannot be made more precise,
the existing gradual-typing behavior applies. Explicit annotations can pin a
parameter to a concrete or abstract type. Captured values retain their existing
types and checking behavior.

This RFC does not make unannotated `fn` parameters stricter and does not change
the meaning of `Any`. A closure that reaches `Any` through an existing typing
path remains subject to the existing `Any` rules.

## Drawbacks

- A block in value position that reads a single-letter variable, such as
  `let next <- { x + 1 };` inside `fn(x: int)`, is now a closure. When `x` is a
  `fn` parameter, no warning points at it.
- The implicit form can hide parameter names and make a non-trivial expression
  harder to read.
- Alphabetical parameter ordering is predictable but may differ from the order
  a reader expects from the expression.
- A one-expression restriction can require a pipeline or several named helper
  functions for logic that would otherwise fit in a small block.
- The proposal adds syntax whose interaction with nested closures and tooling
  must be implemented consistently in the parser, formatter, LSP, and graph
  views.

## Rationale and alternatives

### Why lower-case letters are implicit parameters

The convention makes the shortest useful closure syntax possible while keeping
captures visually distinct: `a` is a parameter, whereas `minimum_age` is a
capture. Letters are never captured, so a closure reads the same wherever it is
placed. Forbidding them as variables everywhere was rejected: it would break
existing code, and a warning is enough.

### Why parameters are ordered alphabetically

The body does not contain a parameter declaration from which to derive an order.
Alphabetical order is deterministic, independent of source formatting, and
matches the set-based nature of implicit parameter discovery.

### Why allow non-contiguous parameters

`{ a + c }` produces `(a, c)` rather than requiring an unused `b`. Requiring
contiguous letters would make an unrelated spelling choice affect arity and
would add no type-safety benefit.

### Why keep the explicit and named forms

The explicit closure form is useful when parameter names or annotations matter;
the existing `fn` form is useful when statements or a descriptive declaration
matter. A single syntax would either make short closures verbose or make larger
functions opaque.

### Why not make composition part of this RFC

Closures are values that can already be passed to function-taking operations.
Changing `>>` or `|>` at the same time would make it harder to distinguish a
closure design issue from a composition design issue. This RFC only requires
closures to work wherever an existing function value is accepted.

## Prior art

R uses anonymous functions with explicit parameters, for example
`function(x) x + 1`, and lexical capture is familiar to R users. This proposal
keeps that underlying model while adding a concise convention for the common
single-expression case.

Rust closures infer parameter types but still write parameter names; Python and
JavaScript use similar explicit-name forms. Haskell sections and Scala's
placeholder syntax demonstrate the convenience of inferred parameters, while
also showing that implicit names become difficult to read in larger expressions.
TypR adopts the concise convention only for single-expression closures and keeps
the explicit forms for code that needs more structure.

## Unresolved questions

- Is `\\(a, b) expression` the final spelling for explicit closures, or should
  the project choose another token sequence already compatible with the syntax
  manifest?
- Should explicit closures allow a return-type annotation, such as
  `\\(a: int): int a + 1`, or is inference sufficient for the initial feature?
- Should closure diagnostics name inferred parameters explicitly when a type
  error occurs?

Settled on 2026-12-31: single letters are reserved with a warning only, and are
never captured by a closure. The existing checker does not infer the constraints
of `{ a + b }`; `0051-operator-interfaces.md` covers it.

## Future possibilities

- Placeholder parameters beyond single lowercase letters.
- A concise multi-expression closure form, if later experience shows that the
  one-expression rule is too restrictive.
- Explicit capture lists for documentation or capture control.
- Additional composition or pipe conveniences built on top of ordinary
  first-class closure values.

## Implementation checklist

- [ ] `cases/NNNN-implicit-closures/` covering the new behaviour
- [ ] `typr syntax --write` if a lexeme changed (grammars are generated)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
