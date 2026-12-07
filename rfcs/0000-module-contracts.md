- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet (implemented on branch `project-contracts`, not merged)
- **Start date:** 2026-12-06

# Contracts for modules

## Summary

A contract file (`spec/**/*.spec.ty`, RFC 0037) can only promise what the top level of
`TypR/main.ty` defines. A project split into modules (`mod coords;`, `coords::origin()`) cannot
put its API under contract. This RFC lets a contract file hold `module <name> { … }` blocks. The
types of a block live in the contract module `spec::<name>`, which code imports explicitly
(`use spec::coords::Coords;`). Each `@member: T;` in a block promises that module `<name>` of
`TypR/` defines a public `member` of exactly the type `T`.

## Motivation

A real project, `framr` (an animation library: coordinates, positions, objects, circles, a
scene), is split into one module per concept, as TypR encourages:

```typr
# TypR/circle.ty
mod coords;
use coords::Coords;

type Circle <- list { objectId: char, position: Coords };

@pub
let default <- fn(id: char): Circle {
	Circle:{ objectId: id, position: coords::default() }
};
```

Its author wanted `spec/` to be a checkable, read-only statement of what the code must provide,
and wrote one contract file per module. There was no way to say "module `circle` defines
`default: (char) -> Circle`":

- `@default: (char) -> Circle;` at the top of a contract file promises a **top-level**
  `default`. Conformance (`conformance::verify`) looked only at the top-level `let`s of
  `TypR/main.ty`, so it reported `T065` even though `circle::default` exists with exactly that
  type.
- The types of a contract file are woven at the top level. `Coords` declared in
  `spec/coords.spec.ty` is visible everywhere as `Coords`, with nothing in the code saying where
  it comes from.
- Importing the module from the contract (`mod coords;`) reads `TypR/coords.ty`. Until
  decision 0050 this panicked; it is now `T067` ("a contract file does not import modules").

So the author put the whole implementation in `spec/` and left `TypR/` empty: the contract
became the program, and nothing was checked against anything. The ledger lost its point for a
project with modules, which is most projects past a few hundred lines.

## Guide-level explanation

A contract file describes a module of `TypR/` with a `module` block:

```typr
# spec/coords.spec.ty
module coords {
	type Coords <- [2, int];

	@origin: () -> Coords;
	@shift: (Coords, Coords) -> Coords;
};

Test {
	test_that("shift adds", {
		coords::shift(coords::origin(), [1, 1]).expect_equal([1, 1]);
	});
}
```

It reads: "the contract module `spec::coords` has a type `Coords`, which is `[2, int]`. Module
`coords` of `TypR/` defines a public `origin` of type `() -> Coords` and a public `shift` of type
`(Coords, Coords) -> Coords`."

The implementation lives in `TypR/coords.ty`, as usual. It does not declare `Coords`: it imports
it from the contract, so a reader of the file sees where the type comes from.

```typr
# TypR/coords.ty
use spec::coords::Coords;

@pub
let origin <- fn(): Coords { [0, 0] };

@pub
let shift <- fn(a: Coords, b: Coords): Coords { a + b };
```

Every module of `TypR/` reaches the contract's types the same way, and so does every contract
file. A contract file never writes `mod coords;`:

```typr
# spec/circle.spec.ty
use spec::coords::Coords;

module circle {
	type Circle <- list { objectId: char, position: Coords };

	@make: (char) -> Circle;
};
```

```typr
# TypR/circle.ty
use spec::circle::Circle;

@pub
let make <- fn(id: char): Circle { Circle:{ objectId: id, position: [0, 0] } };
```

What the compiler checks, for each `module m { … }` block, when you run `typr check`:

| The code | Error |
|---|---|
| `TypR/` has no module `m`, and the block promises members | `T065`, at the block |
| `m` does not define a promised member | `T065`, at the promise |
| `m` defines it with another type | `T066`, at the promise |
| `m` defines it without `@pub` | `T068`, at the promise |
| `m` declares a type its block declares | `T064`, at the redeclaration |

A promise is checked on its types: the parameter names of the definition do not matter, since a
signature names none.

Teaching it to an R user: a module block is the `NAMESPACE` of a module, with types. It lists
what the module exports and the type of each export, and the compiler checks that the code
matches it. The types themselves live in `spec`, the package of the contract, which the code
imports like any other.

Contracts without module blocks keep their meaning: a top-level `@name: T;` still promises a
top-level `name` in `TypR/main.ty`.

## Reference-level explanation

### Syntax

In a contract file, at the top level:

```
module <name> { <item>* };
<item> ::= type declaration | @<member>: <type>; | use spec::<module>::…; | comment
use spec::<module>::<selector>;
```

- No new syntax: `module`, `@name: T;` and `use a::b::c;` already parse, and `module` already
  accepts a lowercase name (`module coords { … }`), the naming of file modules. The syntax
  manifest is unchanged.
- `<name>` is a module of `TypR/` at the top level of the program: a file module
  (`mod <name>;`, file `TypR/<name>.ty`) or an inline one.
- In a block, a `let` (`T063`), a `mod x;` or a `use` of anything but `spec` (`T067`), a nested
  `module` or any other statement (`T063`) is rejected.
- Two blocks for the same module, in one file or in two, are merged.
- `use spec::m::…;` is allowed anywhere in a contract file. A file's top-level `use spec::…;`
  apply to its blocks as well.
- `spec` is the reserved name of the contract module (`conformance::CONTRACT_ROOT`): a project
  with module blocks cannot have a module or a top-level name `spec` of its own.

### Typing rules

**The contract module.** Conformance builds `module spec { module m { … }; … }` from the blocks,
one nested module per block, in dependency order (a block that imports another comes after
it). Inside it, `use spec::m::T;` is rewritten `use m::T;`, a sibling. Each type of a block is
made public. The root has a new position, `ModulePosition::Contract`: unlike an ordinary module,
it exports its nested modules (the type checker puts `coords` among the public members of
`spec`), so `use spec::coords::Coords;` resolves through the existing multi-segment path of
`use`. Nested modules of ordinary modules stay private.

**The project** (`typr check`, `typr build`, the LSP on `TypR/main.ty`), after module
expansion:

1. The program is: the contract's top-level types, the `spec` module, `TypR/`, the contract's
   top-level `use spec::…;` (only when it has tests, and leaving out an import `TypR/` already
   makes at its top level, which would be a conflict), then its tests.
2. A type of the block for `m` that module `m` declares again is `T064`.
3. For each promise `@f: T;` of the block for `m`:
   - no module `m` at the top level of `TypR/`: one `T065` for the block. A block with types
     only promises nothing about `TypR/` (it describes `spec::m`), and needs no module `m`;
   - `f` is a private member of `m`: `T068`;
   - `f` is not a member of `m`: `T065`;
   - `f` is public with another type: `T066`. The comparison is exact (decision 0033) except for
     parameter names (`conformance::same_signature`): both types are reduced in `m`'s own
     context first, so an alias and its definition compare equal.
4. Top-level types, promises and tests keep the rules of RFC 0037. The comparison ignores
   parameter names there too: before this RFC, `@distance: (Meters, Meters) -> int;` rejected
   `fn(x: Meters, y: Meters)` because the signature's parameters are numbered `a`, `b`
   (case 0189).

**A contract file checked alone** (gate 1, `typr check spec/<file>.spec.ty`, decision 0050):
the `spec` module, then for each block a stand-in module `m` with position `Contract`, which
imports `spec::m::*` and holds the promises as public signatures. Tests can call `m::f(…)`
before `TypR/` defines `m`. The stand-ins are only type-checked, never emitted.

**A file of `TypR/` checked alone** (the LSP, `typr check TypR/coords.ty`): the `spec` module
is woven before it, without the promises, so `use spec::coords::Coords;` resolves.

### Emitted R

The `spec` module is emitted like an external module, in its own file `R/spec.R`: an environment
holding one environment per block, each with the constructors and validators of its types.

```r
spec <- new.env(parent = emptyenv())
local({
coords <- new.env(parent = emptyenv())
local({
Coords <- function(x) { as.Coords(x) }
# as.Coords, validate_Coords …
coords$Coords <- Coords
})
spec$coords <- coords
})
```

A file that imports from it gets `#' @include spec.R` (so the package collates it first) and the
usual binding:

```r
#' @include spec.R
coords <- new.env(parent = emptyenv())
local({
Coords <- spec$coords$Coords
# …
})
```

Contract tests are emitted in the test build, calling `coords$shift(…)` as any call to a module
member does.

### Error messages

```
× Type error: The contract promises `coords::shift`, and TypR/ does not define it.
   ╭─[spec/coords.spec.ty:4:3]
 4 │   @shift: (Coords, Coords) -> Coords;
   ·   ▲
   ·   ╰── Promised: fn(a: Coords, b: Coords) -> Coords
  help: In a contract file, `@name: type;` means the project defines `name` with exactly that
        signature.
```

```
× Type error: The contract describes module `coords`, and TypR/ has no such module.
  help: Add TypR/coords.ty and `mod coords;` in TypR/main.ty, or an inline `module coords { … }`.
```

```
× Type error: `coords::origin` is promised by the contract, and it is not public.
   ╭─[spec/coords.spec.ty:3:3]
  help: Add `@pub` before its `let`: a promise is part of the module's API.
```

`T068` is a new code, in `typr_error::CODES`. The missing-module error shares `T065` with the
missing member.

## Verdict changes

None: no existing witness changes verdict. Module blocks are a new form; top-level contracts
keep their meaning, apart from parameter names no longer counting (a promise that was rejected
only for its parameter names now passes). Witnesses are single programs, prepended with the
contract's top-level types (`ledger.rs`), and cannot pair a module block with a module
implementation, so module contracts are pinned by cases:

- `cases/0189-parameter-names-are-not-part-of-a-promise`;
- `cases/0190-module-contract-conforms`: `typr build` passes and emits `R/spec.R`;
- `cases/0191-module-contract-violations`: `T068`, `T065` and `T066` at the promises.

## Gradual typing

Unchanged from RFC 0037. A promise may use `Any`; the member it names may be unannotated, and
its inferred type is what is compared. A module with no block in `spec/` is not under contract
at all: putting a project under contract can go module by module.

## Drawbacks

- **Two ways to promise.** A top-level `@f: T;` and a `module m { @f: T; }` coexist. A user who
  writes the first for a module member gets `T065` and has to learn the second.
- **Two paths for a module's type.** The code imports `spec::coords::Coords`, not
  `coords::Coords`: the type belongs to the contract, the functions to the module. A module
  that re-exported the contract's types would blur that line, and is not provided.
- **A reserved name.** `spec` cannot be a module or a top-level name in a project with module
  blocks; nothing reports the clash yet beyond the type checker's own conflict.
- **A special module position.** `ModulePosition::Contract` exports nested modules and
  signatures, which no module written by hand can do. It is one more case for the type checker
  and the transpiler to keep apart.

## Rationale and alternatives

- **Inject the block types into module `m`** (the top-level rule of RFC 0037). Simplest, and
  `coords::Coords` keeps working, but `TypR/coords.ty` uses a type it neither declares nor
  imports. Rejected by the maintainer in favour of an explicit import.
- **`use coords::Coords;` inside module `coords`**: the block types as members of `coords`, and
  the module importing its own name. No new path, but a self-import reads as an error, and the
  type would be reachable both before and after the `use`.
- **Map files to modules by name** (`spec/coords.spec.ty` is the contract of `TypR/coords.ty`, as
  `coords.mli` is the interface of `coords.ml` in OCaml). Rejected because it changes the meaning
  of existing contract files: `spec/distance.spec.ty` (case 0153) promises a top-level
  `distance`. The file-name convention is still recommended, without being a rule.
- **Qualified promises**, `@coords::default: () -> Coords;`. It does not parse today, and it
  leaves the types, half of framr's contract, global.
- **Do nothing**: projects with a contract stay flat.

## Prior art

- **R:** `NAMESPACE` lists what a package exports, without types. Packages such as `checkmate`
  or `typed` check arguments at run time, per function.
- **OCaml:** `.mli` files are module signatures checked against `.ml` implementations, by file
  name: the closest model, and the alternative above.
- **TypeScript:** `.d.ts` declaration files, with `declare module "name" { … }` blocks that
  describe a module from outside. The block syntax follows this.
- **Rust:** a trait states an API per type, not per module; there is no module signature.

## Unresolved questions

Settled by the maintainer (2026-12-06):

1. Lowercase module names: allowed everywhere. They already were; no change.
2. A promised member must be `@pub`; a private one is `T068`.
3. The block types are imported explicitly, through the contract module: `use spec::m::T;`.

Still open:

4. A top-level contract type cannot name a block type: the top-level types are woven before the
   `spec` module. Move it into a block, or weave the top-level types after `spec` and lose the
   other direction.
5. A reserved-name check: report a `TypR/` module or top-level name `spec` with its own message.
6. Should ordinary nested modules become exportable (`@pub module`), which would make
   `ModulePosition::Contract` a plain `@pub` on nested modules?

## Future possibilities

- Nested modules: `module geometry::coords { … }`.
- A contract for an R package the project calls (RFC 0037, unresolved question 4), with the
  same block form: `module ggplot2 { @aes: … }`.
- Generating a first contract from existing code: `typr spec init` writes the module blocks of
  `TypR/` as they are, for a human to edit and lock.

## Implementation checklist

- [x] `cases/NNNN-slug/` covering the new behaviour (0189, 0190, 0191)
- [x] `typr syntax --write` if a lexeme changed: no lexeme changed
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
