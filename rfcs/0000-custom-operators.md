- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** working tree (branch `project-contracts`), not released
- **Start date:** 2026-12-29

# Custom symbolic operators

## Summary

A function whose backticked name is made of operator symbols, such as `` `>>` `` or `` `>=>` ``,
defines an infix operator. It is used bare, like `+`: `inc >> double`. The emitted R adds the
percent signs that R requires, so the operator is `%>>%` on the R side.

## Motivation

TypR already lets a function named `` `+` `` overload `+`. It also accepts R's own form for new
operators, and function composition can be written today:

```typr
let `%>>%` <- fn(f: (A) -> B, g: (B) -> C): (A) -> C {
  fn(x: A): C { g(f(x)) }
};
let h <- inc %>>% double;
```

The percent signs are there for R's parser and mean nothing to the reader. They weigh most on
the operators that are used in chains, which is the whole point of combinators. The bare form is
a syntax error today:

```typr
let h <- inc >> double;    # Syntax error: Unknown element `>> double;`
```

## Guide-level explanation

To create an operator, define a function of two parameters and put its symbol between backticks:

```typr
let `>>` <- fn(f: (A) -> B, g: (B) -> C): (A) -> C {
  fn(x: A): C { g(f(x)) }
};

let inc <- fn(x: int): int { x + 1 };
let label <- fn(x: int): char { "done" };

let h <- inc >> label;     # (int) -> char
h(3);
```

Backticks define the operator or name it as a value; using it needs none. This is the rule `+`
already follows. The types are checked as for any call: `label >> inc` is refused, because
`label` returns a `char` and `inc` takes an `int`.

The Kleisli operator chains functions that may return nothing:

```typr
let `>=>` <- fn(f: (A) -> Option<B>, g: (B) -> Option<C>): (A) -> Option<C> {
  fn(x: A): Option<C> {
    match f(x) { .Some(v) => g(v), .None => .None }
  }
};

let quarter <- half >=> half;
```

For someone who knows R: `>>` in TypR is `%>>%` in R. An R user of your package writes
`inc %>>% label`.

## Reference-level explanation

### Syntax

An **operator name** is a run of two or more characters from this set:

```
<  >  =  &  |  +  *  /  ^  ~  ?
```

- **Longest run wins.** `a >=> b` is one operator, not `>=` followed by `>`.
- **`-` and `!` are excluded.** They are also prefixes, and `x*-1`, `x>-1` and `a&&!b` are valid
  today. Without them in the set, those expressions keep their meaning with no spacing rule.
- **`%`, `.`, `:`, `$`, `@` and `#` are excluded.** They already open other forms.
- **Reserved runs** keep their meaning and cannot be defined as new operators: `==`, `<=`, `>=`,
  `&&`, `||`, `|>`, `=>`. `//` and `/*` are also reserved, so the "comments start with `#`"
  diagnostic survives. The existing overloads of built-in operators do not change.
- **Single characters** are not operator names. `^`, `~` and `?` alone stay syntax errors.

The definition form needs no new syntax: `quoted_variable` already accepts it. The infix form is
added to the expression tokenizer only (`parsing/elements.rs::operator_like_token`), before
`element_operator_token`. It must **not** go in the shared `operators.rs::op`, which the type
grammar also calls: `Option<Option<int>>` ends in `>>`. The token becomes the existing
`Op::Custom`.

The comment on `op` explains why `++`, `**` and similar were removed: they parsed, then failed
later with a confusing message. They become valid operator names again here, so the undefined
operator needs its own error (below).

The syntax manifest gets one rule for these runs, placed before `operators.comparison`.

### Name

`` `>>` `` and `` `%>>%` `` are the **same name**. A backticked operator name is stored as
`%>>%`, in definitions, uses, imports and exports. An operator imported from an R package as
`%<>%` can therefore be used as `<>`.

The rule only covers operator names as defined above. `%+%` and `%>%` remain distinct from `+`
and `>`, and word operators such as `%in%` keep their percent signs.

### Precedence and associativity

All custom operators, bare or with percent signs, share one level: the loosest, left-associative.
This is what `%op%` has in TypR today, so no program changes meaning:

| Written | Read as |
|---|---|
| `a >> b >> c` | `(a >> b) >> c` |
| `1 + 2 <+> 3 * 4` | `(1 + 2) <+> (3 * 4)` |
| `x \|> f >> g` | `(x \|> f) >> g` |

The last line is a trap. To apply a composition, name it first (`let h <- f >> g; h(x)`):
piping into a parenthesized expression, `x |> (f >> g)`, is not supported yet (case 0230).

This differs from R, where `%op%` binds tighter than `*`. The emitted R must not depend on R's
precedence.

### Typing rules

None are new. `a >> b` is typed as the call `` `%>>%`(a, b) ``, which is what
`typing_operator_call` does for `Op::Custom`. Generics, overloads and lifting apply as in any
call. An operator must have exactly two parameters without a default value.

### Emitted R

```r
`%>>%.function` <- (function(f, g) { ... })

h <- `%>>%`(inc.integer, label.integer)
```

This is the current output for `%>>%`. The prefix form is correct whatever the precedence, and is
the form `+` takes when it is overloaded. Emitting `inc.integer %>>% label.integer` is left to
[Unresolved questions](#unresolved-questions).

### Error messages

Undefined operator:

```
Type error: Operator `>>` is not defined.
  help: Define it with: let `>>` <- fn(a: ..., b: ...): ... { ... };
```

Reserved name:

```
Syntax error: `=>` is reserved and cannot be defined as an operator.
```

Wrong number of parameters:

```
Type error: Operator `>>` must take exactly 2 parameters, found 3.
```

Every message shows the operator as it was written, never the internal `%>>%`.

### Dispatch on function types

S3 dispatches on the class of the first argument, and every function has the class `function`. A
combinator is therefore emitted as `%>>%.function`, and two overloads whose first parameters are
both functions are refused with T077 (case 0227). A project can have only one `>=>`: one for
`Option` and one for another type need two different symbols. An overload of `>>` on a type that is
not a function, such as a record, is accepted.

Two bugs that blocked the combinators were fixed before this RFC: a first parameter with a concrete
function type (case 0225) and the missing `as.Option` wrapper (case 0226).

## Verdict changes

No existing witness uses a custom operator, so no verdict changes. New witness:

```typr
#@witness RFC-0000
#@expect compiles
#@pending RFC-0000
let `>>` <- fn(f: (A) -> B, g: (B) -> C): (A) -> C {
  fn(x: A): C { g(f(x)) }
};
let inc <- fn(x: int): int { x + 1 };
let label <- fn(x: int): char { "done" };
let h <- inc >> label;
let r: char <- h(3);
```

## Gradual typing

No effect. Operators are functions, and follow the same rules as functions on unannotated code.

## Drawbacks

- Symbolic operators can make code cryptic, and they are hard to search for by name.
- A single precedence level will surprise users who expect `<+>` to bind like `+`.
- TypR and R spell the operator differently, so stack traces show `%>>%`.
- A typo such as `a >> b` for `a > b` is no longer a syntax error. It becomes the
  "not defined" type error.

## Rationale and alternatives

- **Backticks at the use site, `` f `>>` g ``.** Easier to parse, but as heavy as `%>>%`, and
  inconsistent with `+`.
- **A fixed list of operators, such as `>>` and `>=>` only.** Safer for the tokenizer, but each
  new operator would need a compiler release.
- **Recognizing only operators that are declared.** The parser has no symbol table, and imports
  would change how a file parses.
- **Precedence from the first character, as in Scala and OCaml.** `<+>` and `>>` would get
  different levels, which has to be learned, and it would separate `>>` from `%>>%`.
- **Doing nothing.** `%>>%` works. The cost is only readability.

## Prior art

- **R** allows new infix operators only as `%op%`. magrittr made `%>%` common, and R later added
  the native `|>`, partly for readability.
- **F#** defines operators with `let (>>) f g x = ...` and uses them bare. `>>` is in its core
  library; `>=>` is a convention of user libraries.
- **Haskell** has `>>>` and `>=>`, and lets each operator declare its precedence.
- **Scala** and **OCaml** derive precedence from the first character.

## Unresolved questions

1. **Standard library.** Should `>>` be predefined? This RFC only adds the mechanism.
   Recommendation: yes for `>>`, in a follow-up. Not `>=>`: predefining it for
   `Option` would take the only `>=>` a project can have.
2. **Infix output.** Should the emitted R be `f %>>% g`? It reads better, but needs parentheses
   around some operands because R's precedence differs.
3. **`as!` with a generic union.** It fails at run time with or without this feature (case 0231).

## Future possibilities

- Declared precedence and associativity.
- Prefix operators.
- One `>=>` for every type that has a `bind`, which needs type parameters over type constructors.

## Implementation checklist

- [x] `cases/0229-custom-symbolic-operators/` covering definition, use, chaining, `x>-1` and `x*-1`, and each error
- [x] `typr syntax --write` (new rule in the manifest)
- [x] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [x] `Implemented in:` filled in above
