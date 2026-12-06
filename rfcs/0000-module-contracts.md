- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-06

# Contracts for modules

## Summary

A contract file (`spec/**/*.spec.ty`, RFC 0037) can only promise what the top level of
`TypR/main.ty` defines. A project split into modules (`mod coords;`, `coords::default()`) cannot
put its API under contract. This RFC lets a contract file hold `module <name> { … }` blocks: the
types of the block belong to module `<name>` of `TypR/`, and each `@member: T;` in it promises
that the module defines a public `member` with exactly the type `T`.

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
and wrote one contract file per module. There is no way to say "module `circle` defines
`default: (char) -> Circle`":

- `@default: (char) -> Circle;` at the top of a contract file promises a **top-level**
  `default`. Conformance (`conformance::verify`) looks only at the top-level `let`s of
  `TypR/main.ty`, so it reports `T065` ("TypR/ does not define `default`") even though
  `circle::default` exists with exactly that type.
- The types of a contract file are woven at the top level. `Coords` declared in
  `spec/coords.spec.ty` is visible in every module as `Coords`, but not as `coords::Coords`, the
  name the rest of the code uses.
- Importing the module from the contract (`mod coords;`, `use coords::Coords;`) reads
  `TypR/coords.ty`. Until decision 0050 this panicked or reported every imported name as
  undefined; it is now `T067` ("a contract file does not import modules").

So the author put the whole implementation in `spec/` and left `TypR/` empty: the contract
became the program, and nothing was checked against anything. The ledger loses its point for
any project with modules, which is most projects past a few hundred lines.

## Guide-level explanation

A contract file can describe a module of `TypR/` with a `module` block:

```typr
# spec/coords.spec.ty
module coords {
	type Coords <- [2, int];

	@default: () -> Coords;
	@move: (Coords, Coords) -> Coords;
};

Test {
	test_that("move adds", {
		coords::move(coords::default(), [1, 1]).expect_equal([1, 1]);
	});
}
```

It reads: "`TypR/` has a module `coords`. Its type `Coords` is `[2, int]`. It defines a public
`default` of type `() -> Coords` and a public `move` of type `(Coords, Coords) -> Coords`."

The implementation lives in `TypR/coords.ty`, as usual, and does not declare `Coords` again:
the contract gives it.

```typr
# TypR/coords.ty
@pub
let default <- fn(): Coords { [0, 0] };

@pub
let move <- fn(self: Coords, other: Coords): Coords { self + other };
```

Another contract file uses the module's types by their qualified name, or with `use`, as code
does. It does not write `mod coords;`: every module described in `spec/` is visible from every
contract file.

```typr
# spec/circle.spec.ty
use coords::Coords;

module circle {
	type Circle <- list { objectId: char, position: Coords };

	@default: (char) -> Circle;
};
```

What the compiler checks, for each `module m { … }` block, when you run `typr check`:

| The code | Error |
|---|---|
| `TypR/` has no module `m` | `T065`, at the block |
| `m` does not define a promised member | `T065`, at the promise |
| `m` defines it with another type | `T066`, at the promise |
| `m` defines it without `@pub` | `T068`, at the promise |
| `m` declares a type the block declares | `T064`, at the redeclaration |

Teaching it to an R user: a module block is the `NAMESPACE` of a module, with types. It lists
what the module exports and the type of each export, and the compiler checks that the code
matches it.

Contracts without module blocks keep their meaning: a top-level `@name: T;` still promises a
top-level `name` in `TypR/main.ty`.

## Reference-level explanation

### Syntax

In a contract file, at the top level only:

```
module <name> { <item>* };
<item> ::= type declaration | @<member>: <type>; | comment
```

- `<name>` is the name of a module of `TypR/`: a file module (`mod <name>;` in `TypR/`, file
  `TypR/<name>.ty`) or an inline one (`module <name> { … }` in `TypR/`). File modules are
  lowercase, and today the parser only accepts a capitalized name after `module`
  (`module coords {` is a syntax error). This RFC accepts a lowercase name after `module` in a
  contract file. See *Unresolved questions* for doing it everywhere.
- A block may not contain a definition (`let x <- fn…` with a body: `T063`), a `Test {}`
  (tests stay at the top level and call `m::member`), or a nested `module`.
- Two blocks for the same module, in one file or in two, are merged; a member promised twice
  is `T066` if the two types differ.
- `use m::T;` and `use m::{…};` are allowed in a contract file when a contract file declares a
  block for `m`. `mod m;` is still `T067`, and so is `use m` for a module no contract
  describes.

No new lexeme: `module` and `@name: T;` already exist. The syntax manifest is unchanged unless
lowercase module names are accepted everywhere.

### Typing rules

**The contract checked alone** (gate 1, `typr check spec/<file>.spec.ty`, decision 0050):
a block is type-checked as a module whose promised members are public signatures. Today a
signature inside a module is not visible from outside (`Geo::dflt` is "not defined in this
scope" when `Geo` holds `@dflt: () -> Coords;`). Conformance builds the module itself rather
than relying on that: it turns each promise into a public signature of the module before type
checking, so tests can call `coords::move(…)` before the code exists.

**The project** (`typr check`, `typr build`, the LSP on `TypR/main.ty`), after module
expansion:

1. The types of a block for `m` are inserted at the start of the body of module `m`, in
   dependency order (as the top-level contract types are, `conformance::in_dependency_order`).
   They are public: `m::T` and `use m::T` work everywhere in `TypR/`.
2. A type of the block that `m` declares again is `T064`, at the redeclaration.
3. For each promise `@f: T;` of the block, the member `f` of module `m` is looked up in the
   typed context (the fields of `m`'s `Type::Module`):
   - no module `m`: one `T065` for the block;
   - no member `f`: `T065`;
   - a member whose type is not exactly `T`: `T066`. "Exactly", for the reason RFC 0037
     gives (function subtyping is weak, decision 0033);
   - a member that is not `@pub`: `T068`.
4. Top-level types, promises and tests keep the rules of RFC 0037.

The LSP on a file of `TypR/` other than `main.ty` (decision 0050) gets the types of the block
for the module that file defines, and `T064`. Conformance (`T065`, `T066`, `T068`) is reported
on `TypR/main.ty`, on the contract file, and by `typr check`.

### Interaction with what already exists

- **Modules.** Only modules of `TypR/` directly named in a block. A module nested in another is
  out of scope (see *Future possibilities*).
- **Interfaces, generics.** A promised type may be generic or an interface; the comparison
  stays exact equality of types, as for top-level promises.
- **Witnesses.** A witness is one program, prepended with the contract's top-level types
  (`ledger.rs`). It cannot pair a module block with a module implementation, so module
  contracts are covered by cases, not witnesses.
- **`typr build --contracts`** (`type_contracts.rs`, the R contracts file of a non-package
  project) is unrelated: it emits validators for the types of `TypR/main.ty`. Types injected
  from a module block are types of the module like any other and are emitted the same way.

### Emitted R

None for the contract itself: contract files are never compiled. The types injected into a
module are emitted where the module's own types are (constructors, validators, registry), as if
they were written in `TypR/m.ty`. Contract tests are emitted in the test build, calling
`m$member` as any call to a module member does.

### Error messages

```
× Type error: The contract promises `coords::move`, and module coords does not define it.
   ╭─[spec/coords.spec.ty:5:2]
 5 │     @move: (Coords, Coords) -> Coords;
   ·     ▲
   ·     ╰── Promised: fn(Coords, Coords) -> Coords
  help: In a module block, `@name: type;` means the module defines a public `name` with
        exactly that type.
```

```
× Type error: The contract describes module `coords`, and TypR/ has no such module.
  help: Add `TypR/coords.ty` and `mod coords;` in TypR/main.ty, or an inline `module coords`.
```

```
× Type error: `coords::move` is promised by the contract, and it is not public.
   ╭─[TypR/coords.ty:4:1]
  help: Add `@pub` before its `let`: a promise is part of the module's API.
```

`T068` is a new code, added to `typr_error::CODES`.

## Verdict changes

None: no existing witness changes verdict. Module blocks are a new form; top-level contracts
keep their meaning, and witnesses cannot express a module contract (see *Interaction*). The
behaviour is pinned by cases instead:

- a module block whose module conforms: `typr check` passes;
- a missing member, a different type, a private member, a missing module: `T065`, `T066`,
  `T068`, `T065`;
- a type of the block used as `m::T` in another module of `TypR/`;
- framr's layout rewritten as module blocks: the contract checks alone before `TypR/` exists,
  and the project checks once it does.

## Gradual typing

Unchanged from RFC 0037. A promise may use `Any`; the member it names may be unannotated, and
its inferred type is what is compared, exactly. A module with no block in `spec/` is not under
contract at all: putting a project under contract can go module by module.

## Drawbacks

- **Two ways to promise.** A top-level `@f: T;` and a `module m { @f: T; }` coexist. A user who
  writes the first for a module member gets `T065` and has to learn the second. The `T065`
  message can say "did you mean `module m { … }`?" when a module defines `f`.
- **The contract writes into the code.** Types from `spec/` appear inside a module of `TypR/`
  that does not declare them. Reading `TypR/coords.ty` alone, `Coords` comes from nowhere. The
  top-level contract types already work this way (RFC 0037), and the LSP's hover and
  go-to-definition must lead to `spec/`.
- **Lowercase `module` names in contract files only** is a grammar that depends on where the
  file is. That is the price of not deciding the naming question here.

## Rationale and alternatives

- **Map files to modules by name** (`spec/coords.spec.ty` is the contract of `TypR/coords.ty`,
  as `coords.mli` is the interface of `coords.ml` in OCaml). No new form, and it matches how
  people already lay out `spec/`. Rejected because it changes the meaning of every existing
  contract file: `spec/distance.spec.ty` (case 0153) promises a top-level `distance`, and would
  start promising a module `distance` that does not exist. The rule would need an exception
  ("unless no such module exists") that makes the meaning of a file depend on the code it is
  checked against. A file-name convention is still recommended (`spec/coords.spec.ty` holds
  `module coords`), without being a rule.
- **Qualified promises**, `@coords::default: () -> Coords;` at the top level. Smaller, but
  `@coords::default` does not parse today either, and the types stay global: `Coords` would
  still not be `coords::Coords`. It covers functions and leaves the types, half of framr's
  contract, out.
- **Do nothing**: projects with a contract stay flat. The cost is that the ledger only applies
  to small projects, and that an author who wants a spec puts the code in `spec/`, as happened.

## Prior art

- **R:** `NAMESPACE` lists what a package exports, without types. Packages such as
  `checkmate` or `typed` check arguments at run time, per function. Nothing in R states a
  module's typed API apart from its code.
- **OCaml:** `.mli` files are module signatures checked against `.ml` implementations, by file
  name. This is the closest model and the alternative above. OCaml programmers value it, and
  regret that the file pairing hides which signature applies.
- **TypeScript:** `.d.ts` declaration files, with `declare module "name" { … }` blocks that
  describe a module from outside. The proposed syntax follows this.
- **Rust:** a trait states an API, but per type, not per module; there is no module signature.

## Unresolved questions

To settle before merge:

1. **Lowercase module names.** Accept `module coords {` everywhere (inline modules and file
   modules would then share one naming rule), or only in contract files. Why inline module
   names are capitalized today should be found out first.
2. **`@pub` and `T068`.** Should a promise require the member to be public, or is a promised
   private member legitimate (a contract on internals, for tests)? This RFC says public.
3. **Injecting types into the module**, or requiring the module to `use` them from the
   contract. Injection matches the top-level rule of RFC 0037. Requiring `use` makes
   `TypR/coords.ty` readable alone, but it is a different rule for modules and for the top
   level.

To settle during implementation:

4. Where module expansion and weaving meet: after `metaprogrammation`, the `Lang::Module` of `m`
   is found and its body prefixed. Inline and file modules must give the same result.
5. How the LSP's go-to-definition reaches a type declared in a module block.

## Future possibilities

- Nested modules: `module geometry::coords { … }`.
- A contract for an R package the project calls (RFC 0037, unresolved question 4), with the
  same block form: `module ggplot2 { @aes: … }`.
- Generating a first contract from existing code: `typr spec init` writes the module blocks
  of `TypR/` as they are, for a human to edit and lock.

## Implementation checklist

- [ ] `cases/NNNN-slug/` covering the new behaviour
- [ ] `typr syntax --write` if a lexeme changed (grammars are generated)
- [ ] `syntaxe.md` updated in both copies (this repo and `typr.github.io`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
