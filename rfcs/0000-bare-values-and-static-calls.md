- **Status:** draft
- **RFC PR:** —
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2027-01-01

# Bare values and statically resolved calls

## Summary

TypR stops using the S3 class of a value as a copy of its static type. Primitives, arrays of
primitives, aliases of these and functions become plain R values. A call whose receiver type is known
is emitted as a direct call to the chosen definition; `UseMethod` is kept for the calls that are
really open (interfaces, `Any`, callers written in R). Generated code no longer redefines an R
function. This amends RFC-0033 and revises decisions 0034 and 0044. It relies on decision 0052: an
alias, including a named record, is always transparent.

## Motivation

The checker is structural and `UseMethod` is nominal. The class vector is fixed when a value is
built, but a structural type has an open set of supertypes, some of them declared later. No class
vector can list them all. Four kinds of failures follow, all of them accepted by `typr check`.

**The checker accepts a call and R finds no method** (cases 0307 to 0313).

```typr
type Pa <- list { x: int };
type Pb <- list { x: int };
let who <- fn(a: Pa): int { a$x };
who(Pb:{ x: 1 });   # no applicable method for 'who' applied to c('Pb', 'list')
```

**Two definitions get one R name, and the last one wins** (cases 0300 to 0303).

```typr
let join2 <- fn(a: int, b: int): char { "int" };
let join2 <- fn(a: int, b: char): char { "char" };
join2(1, 2);        # "char": both are emitted as `join2.integer`
```

**The class survives an operation and becomes wrong.** `7 / 2` is `3.5` with class `integer`, and an
`int` field accepts it (case 0314). `n + Sys.Date()` loses the `Date` class (case 0316).

**The prelude redefines R.** `generic_functions.R` writes a `UseMethod` stub for each typed name of
the standard library. In a built test package with 5 exported names, `NAMESPACE` exports 77 names, 34
of which mask R. After `library()` of that package, 53 of 141 ordinary R snippets fail, including
`sum(1:3)` and `nrow(mtcars)` (cases 0183, 0318 to 0320).

A hand-written simulation of this proposal was measured with the same scripts. Behaviour differences
with plain R, over 118 base operations and 10 kinds of values, go from 236 to 42, and from 114 to 0
for primitives and their aliases. The snippets and operations were hand-picked: the figures compare
two representations, they do not estimate how often users hit a problem.

## Guide-level explanation

> **A TypR value is the R value you would have written.** `let n <- 3;` is `3L`. A `Coords` declared
> as `[2, int]` is an integer vector of length 2. `class()`, `identical()`, `is.vector()` and
> arithmetic behave as in R.
>
> **Records and tags are lists with a label.** `Point:{ x: 1, y: 2 }` is a list of class
> `c("Point", "list")`. The label lets R find `print.Point`. It is not the type: a record with the
> same fields is a `Point` too, whatever its label.
>
> **TypR chooses the function, not R.** With `move` defined on `Point`, `move(p)` is compiled to
> `move.Point(p)`.

**An alias never makes a new type.** These two definitions are the same one, written twice:

```typr
type Meters <- num;
type Seconds <- num;
let unit_of <- fn(a: Meters): char { "m" };
let unit_of <- fn(a: Seconds): char { "s" };   # Type error: same signature
```

The same holds for two records with the same fields. To get two distinct types, use `opaque`.

For someone who knows R but not TypR: *"Read the generated file. It is the R you would write if you
always knew which method was going to be called."*

## Reference-level explanation

### Syntax

Unchanged.

### Values

| TypR type | R value |
|---|---|
| `int`, `num`, `char`, `bool` and literals of these | atomic vector of length 1, no attribute |
| `[n, T]` with `T` primitive | atomic vector, no attribute |
| alias of any type without a label | the R value of that type |
| record built by a named constructor | list, class `c("Point", "list")` |
| anonymous record | plain list |
| tag `.Circle(x)` | `list("Circle", body = x)`, class `c("Circle", "list")` |
| `opaque` type | its underlying value with its own class |
| function | plain R function |
| `null` | `NULL` |
| `Any`, `Foreign` | untouched |

- `"list"` stays in the class vector: without it, `as.data.frame()` and `data.frame()` reject the value.
- A union name is not in the class of a tag. One tag can belong to several unions.
- Arrays of records or tags keep their present container. The layout of nested arrays belongs to
  RFC-0044.
- `Integer`, `Number`, `Character`, `Boolean`, `Generic`, `Any`, `ArrayN`, `FunctionN`, `UnionN` and
  the attribute `typed_dim` on atomic values disappear.

A label is a hint for R. **No TypR rule may depend on a label being present or absent**, except the
open dispatch below, which sets the labels it needs.

### Typing rules

1. Signatures are compared after expanding transparent aliases. Two definitions of one name with the
   same parameter types are an error (new code, T091 if still free). Redefinition with the same
   *written* types is covered too.
2. Overlapping overloads are accepted only if one is strictly more specific than the other. The most
   specific one that applies is chosen, at compile time. `User` is more specific than `Named` when it
   has all its fields and more.
3. Whether a type satisfies an interface is decided on the expanded type. `Pa`, `Pb` and
   `list{x: int}` satisfy the same interfaces, through the same definitions.
4. Overloads that R cannot tell apart are an error when they are reached by open dispatch or exported
   (new code, T092 if still free): `int` and `[3, int]`, or `[2, int]` and `[3, int]`. They stay legal
   for direct calls.

### Calls

| Receiver | Emitted R |
|---|---|
| static type known | direct call to the definition |
| a union, with one definition for the union | direct call; the body tests the variant |
| bounded by an interface, or `Any` | the generic, through `UseMethod` |
| an R function | its R name |

This holds for every argument position, for lifted calls (`vapply` calls the chosen definition), for a
function passed as a value and for operators: `v1 + v2` on records is emitted as
`` `+.Vc`(v1, v2) ``. Operators on primitives keep the R operator.

**Entering an open position.** When an argument goes to a parameter typed by an interface, the
compiler knows its static type, so it knows which definitions satisfy the interface. If these
definitions are found by a label, the argument is labelled at that point:

```r
pr(typr_label(vb, "Pa"))    # `show1` is defined on Pa, vb was built as a Pb
```

`typr_label` puts the labels it is given first, most specific first, and keeps the others. It is not
emitted when the static type comes from a constructor that already sets the label. For primitives, R's
implicit class is enough (`show1.integer`, `show1.numeric`, `show1.NULL`). A definition on a union
with primitive members (`int | null`) is registered once for each member.

A value of static type `Any` cannot be labelled. It is dispatched on the class it has, as today.

### Names

- A definition is emitted as `name.Suffix`, where the suffix comes from the first parameter, as today.
  If two definitions of a name would collide, each takes as many parameters as needed:
  `join2.integer.integer`, `join2.integer.character`. If all their parameter classes are equal, a
  number follows, in order of definition: `kind.integer.1`, `kind.integer.2`.
- The suffix for a primitive or its alias is R's implicit class. The suffix for a record is the alias
  written in the definition.
- The compiler's own functions move to a reserved prefix (`typr_as_Point`). `as.Point` and
  `validate_Point` stay as public names, since RFC-0039 publishes validators and the registry names
  them. `as.T` is not generated when R already has that name (`as.Date`, `as.factor`), or when a user
  function takes it (cases 0304, 0305).

### Generics, exports and the prelude

- A generic is emitted only when an exported function or an open call needs it.
- It has the parameter names of the definition, so that `move(pt = p, d = 1L)` works from R.
- If R already has an S3 generic of that name (`print`, `format`), only the method is registered.
- If R has an ordinary function of that name (`nchar`), a generic is emitted only if the user exports
  it. Its `.default` forwards to the R function with the same parameters, and is registered.
- Exported overloads that differ after the first parameter get one generated method that tests the
  other arguments (`is.character(b)`).
- Nothing from `std.R` is exported. On primitives, a standard-library call is emitted as the R
  function (`base::max(v)`). Where TypR's meaning differs from R's (`strsplit`, `factor`, `unlink`),
  or where the value is a TypR container, it is emitted as a helper with the `typr_` prefix.

### Erasure (amends RFC-0033)

- Rule 1 stays, for records and tags only, and applies to every R function, including a bare
  `identical` (case 0317). It is still needed: two records of the same type can have different labels.
- Rule 2 stays for records: a result typed as a named record gets its label back.
- Rule 3 disappears. A callback needs no relabelled arguments: calls in its body are direct, and open
  calls label their own arguments.
- Rule 4 disappears with the forwarding `.default` methods.

### Integer overflow

`Ops.Integer` needs the `Integer` class, so it disappears. An `int` expression made of `+`, `-` or `*`
is wrapped once, whatever its depth:

```r
typr_int(a * b + 1L)
typr_int <- function(x) {
  if (anyNA(x)) stop("integer overflow", call. = FALSE)
  x
}
```

An `int` never holds `NA`, so an `NA` in the result comes from an overflow. This also covers vectors,
which are not checked today (case 0315). R's own warning is left in place before the error: silencing it
would also hide recycling warnings, and makes the check several times slower. The wrapper is omitted when refinements bound the result.

### Emitted R

Overloads (`join2` above). Before, then after:

```r
join2(1L |> as.Integer(), 2L |> as.Integer())
```

```r
`join2.integer.integer`   <- function(a, b) "int"
`join2.integer.character` <- function(a, b) "char"
join2.integer.integer(1L, 2L)
```

A function on an alias:

```typr
type Coords <- [2, int];
let size <- fn(a: Coords): int { length(a) };
size([1, 2]);
```

```r
size.integer <- function(a) length(a)
size.integer(c(1L, 2L))
```

`Coords` is a name for `[2, int]`, so the suffix is R's implicit class.

An exported function in a package:

```r
#' @export
move <- function(pt, d) UseMethod("move")
#' @export
#' @method move Point
move.Point <- function(pt, d) Point(x = typr_int(pt$x + d), y = pt$y)
```

### Error messages

```
× Type error: `unit_of` is already defined for `num`.
  `Meters` and `Seconds` are two names of the same type.
  help: declare `opaque Seconds <- num;` to make it a distinct type
```

```
× Type error: R cannot tell `kind(int)` from `kind([3, int])`: both are integer vectors.
  help: `kind` is exported, so R chooses the method. Rename one of the two
```

### Properties to test

1. **Canonicity.** Two equal values of one type are `identical` once labels are erased.
2. **Transparency.** An R function gives the same result on a TypR value and on its plain R equivalent,
   labels aside.
3. **Coherence.** The definition that runs is the one the checker chose.
4. **Injectivity.** Two definitions have two R names, and neither is a name R already uses for
   something else.
5. **Conservativity.** Loading TypR code changes the result of no R program that does not use it.

Scripts for 2 and 5 exist already, outside this repository (`rapports/etude-r-genere/sondes/`). They
move to the test suite with the implementation.

## Verdict changes

No existing witness covers this. New witnesses:

```typr
#@witness RFC-0000
#@expect rejects T091
#@pending RFC-0000
type Meters <- num;
type Seconds <- num;
let unit_of <- fn(a: Meters): char { "m" };
let unit_of <- fn(a: Seconds): char { "s" };
```

```typr
#@witness RFC-0000
#@expect rejects T091
#@pending RFC-0000
type Pa <- list { x: int };
type Pb <- list { x: int };
let who <- fn(a: Pa): char { "a" };
let who <- fn(a: Pb): char { "b" };
```

This one compiles today and must keep compiling:

```typr
#@witness RFC-0000
#@expect compiles
let join2 <- fn(a: int, b: int): char { "int" };
let join2 <- fn(a: int, b: char): char { "char" };
let r1: char <- join2(1, 2);
let r2: char <- join2(1, "x");
```

Decisions: 0034 is revised (`UseMethod` for open dispatch only), 0044 is revised with RFC-0033, and
0035 is extended from `@extern` names to every R name. 0052 is applied. Cases 0300 to 0305, 0307 to
0313 and 0315 to 0320 are expected to close.

## Gradual typing

A parameter without annotation is `Any`. Calls on an `Any` receiver go through the generic, as today,
so unannotated code keeps its meaning. It gains one thing: a value it receives from typed code has the
class an R user expects. An anonymous list typed `Any` still finds no method written for a named
record. Annotating it resolves the call.

## Drawbacks

- **It changes almost every generated file.** Golden files and many expected outputs must be rebuilt.
- **Printing changes.** `print(3)` shows `[1] 3`, as in R, instead of `3`. This settles the question
  recorded in case 0112, in favour of what the `rust` target already prints.
- **Programs with duplicate definitions stop compiling.** Overloads on two aliases already run the
  wrong code. Overloads on two records with the same fields, however, work today and will be rejected.
- **R code that looks at TypR classes breaks:** `inherits(x, "Shape")`, `inherits(x, "Coords")`.
- **`print.Meters` cannot be called by R's auto-print** on a `Meters`. `opaque` is needed.
- **The overflow check is visible** in the generated R, and a scalar addition with a check costs about
  ten times a bare one. It is still about ten times cheaper than the present `Ops.Integer`, and close
  to free on long vectors.
- **Less is checked at run time.** A wrong `@extern` signature is not caught by a failed dispatch any
  more. Dispatch caught it only by accident; `--checked` remains the tool for that.

## Rationale and alternatives

- **Do nothing.** Each failure can be patched, but the first group cannot be closed: a value cannot
  list supertypes that do not exist yet.
- **Add more classes to constructors.** This is the present approach for interfaces and array
  supertypes. It does not cover literals, anonymous records or values returned by R.
- **Convert each argument to the parameter's type** (`f(as.Coords(x))`). It fixes dispatch, but adds
  validation to each call and leaves wrong classes on results.
- **Make named records nominal and keep the other aliases transparent.** It would keep overloads on
  `Pa` and `Pb`, but the same `type` keyword would have two meanings. Rejected by the maintainer;
  `opaque` covers the need.
- **Always send open calls through a table of functions** (Haskell's dictionaries). It needs no label,
  but the R is unreadable and R callers cannot use it.
- **S4 or S7.** Both are nominal, so the same gap remains. S7 is also a package dependency.

## Prior art

- **R itself.** `print(x)` is open, `print.Point(x)` is not, and both are ordinary R. Implicit classes
  already describe plain vectors.
- **TypeScript.** Types are erased and aliases are transparent. Users who want a distinct type must
  brand it by hand; `opaque` is TypR's answer.
- **Rust.** Static dispatch by default and `dyn` for open calls. `type` is transparent, and a newtype
  makes a new type.
- **Kotlin and Scala.** Typed values lowered to host values. Two overloads with the same host signature
  are a compile error, as in rule 4.

## Unresolved questions

Settled by the maintainer (2027-01-01), to be folded into the text above:

1. **`7 / 2` on `int`.** `/` on two `int` has type `num`.
2. **Overloads on `int` and `[n, int]`.** As drafted: allowed for direct calls, rejected when
   exported or open. `[1, int]` and `int` are the same signature (T091).
3. **R callers that pass `1` for `1L`.** No conversion; validators require `is.integer`.

During implementation:

4. How `na` dispatches in an open position: `NA` is `logical`, so it meets a definition on `bool`.
5. How modules expose `name.Suffix` to importers, now that calls name the definition.
6. Whether `State` keeps its run-time class check, which compares class vectors.

Out of scope, since they are bugs independent of this design: named arguments (0306), `null` fields
(0321), nested arrays (0322), `match` and `for` variables (0323, 0324).

## Future possibilities

- Inlining of small functions, now that the definition is known.
- Fewer `erase()` calls, when both arguments are known to have the same label.
- Registering `opaque` types with S4 or S7 generics on request.

## Implementation checklist

Each step keeps the test suite green and can be released alone.

- [x] 1. Reject definitions with the same expanded signature (T091)
- [x] 2. Unique names for definitions, reserved prefix for internal functions
- [ ] 3. Direct calls when the receiver type is known; `typr_label` at open positions
- [ ] 4. Bare primitives, arrays, aliases and functions; `typr_int`; update RFC-0033's rules
- [ ] 5. Generics only on demand; nothing exported from `std.R`
- [ ] Tests for the five properties
- [ ] Cases listed in *Verdict changes* frozen; a new case for `who(Pb:{ x: 1 })`
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
