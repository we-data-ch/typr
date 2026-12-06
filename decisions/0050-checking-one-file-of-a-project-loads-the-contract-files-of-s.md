+++
title = "Checking one file of a project loads the contract files of spec/"
status = "proposed"
date = "2026-12-05"
tags = ["ledger", "tooling", "lsp"]
docs = ["rfcs/0037-project-ledger.md", "crates/typr-core/src/processes/conformance.rs", "crates/typr-lsp/src/contracts.rs"]
proposed_by = "agent"
+++

## Context

RFC-0037 says that `typr check` and `typr build` load every contract file (`spec/**/*.spec.ty`)
before `TypR/`. Only the project check did. The LSP and `typr check <file>` ignored `spec/`:

- a file of `TypR/` using a type declared in `spec/` got "Type alias not found";
- declaring the type again in `TypR/` to silence the editor made the project check fail with
  `T064` ("declared by the contract: remove this declaration");
- `typr check spec/<file>.spec.ty` checked the contract as ordinary code: its `Test {}` blocks
  failed on every promised function ("not defined in this scope"), and `T063` was not checked.

The ledger workflow (`crates/typr-mcp/data/workflow.md`, "When a spec comes in or changes") asks
for `typr check spec/<file>.spec.ty` at gate 1, before any code exists.

## Decision

Checking one file of a project (`typr check <file>` and the LSP) applies the contract files, by
the file's role (`conformance::file_role`):

- **`TypR/main.ty`** is the whole program: it is woven with the whole contract (types, tests)
  and gets `T064`, `T065` and `T066`, as in the project check.
- **Any other file of `TypR/`** sees the contract's types only (`Contract::types_only`) and
  gets `T064`. Tests and promises concern the whole program, not one file.
- **A contract file** (`spec/**/*.spec.ty`, `spec/witnesses/` excluded) is checked in two passes:
  1. *Alone* (`conformance::standalone`): the types and promises of the other contract files,
     then the file, its signatures included. Until `TypR/` defines them, the signatures stand
     for the promised functions. This pass and `T063` are the verdict: they set the exit code.
  2. *Conformance*, when `TypR/main.ty` exists: `TypR/` woven with the contract, the promises
     it does not define yet put in scope as signatures (`conformance::weave_pending`), so a
     missing definition is reported once, as `T065`. The CLI prints these findings without
     failing; the project check (`typr check`) stays the gate. The LSP shows them on the
     contract file, `T065` as a warning and the others as errors.
- **Anything else** (a witness, a script) is checked without the contract.

Around these roles:

- A contract file is parsed **without expanding its imports**: `mod x;` and `use x::…;` would
  read `TypR/x.ty`. Each import is `T067` (`TypeError::ContractImport`), reported by `split`
  and left out of the checked program.
- When a contract file is checked alone, the other contract files give only their **types**
  and promises; their other statements are theirs to answer for. A contract file that does not
  parse is left out with a warning, not a failure.
- The contract's types are woven **in dependency order** (`in_dependency_order`), not in file
  order: `circle.spec.ty` may use a type of `coords.spec.ty`.
- A project with no `TypR/main.ty` is a clean error that says `spec/` cannot stand in for it.
- `typr case add` copies `spec/` into the repro, so a case about conformance keeps its contract.

The LSP reads the other contract files and `TypR/main.ty` from disk.

## Alternatives considered

- **Make the single-file contract check fail on conformance findings.** Rejected: before the
  code exists every promise is `T065`, so gate 1 could never pass.
- **Check a contract file only against `TypR/`.** Rejected for the same reason, and because a
  test calling a promise not yet implemented would produce a second, redundant error.
- **Weave the whole contract into every file of `TypR/`.** Rejected: a module file does not
  define what `main.ty` defines, so its tests and promises would be reported falsely.
- **Read the other buffers open in the editor instead of the disk.** Deferred: it needs the
  LSP to keep a project-wide document store, which it does not have today.

## Consequences

- The editor and the CLI agree with the project check: a contract type is never "unknown" in
  `TypR/`, and a contract can be written and checked before the code.
- A file of `TypR/` other than `main.ty` is not told about a missing or mismatched promise;
  only `main.ty`, the contract file and the project check are.
- An unsaved edit in another buffer is seen once it is saved.
- A project split into modules cannot put a module's API under contract: a promise is a
  top-level name. That is `rfcs/0000-module-contracts.md`, not this decision.
- Reopen this if the project entry point stops being `TypR/main.ty`, or if `T065` should block
  the single-file contract check after the lock (`spec.lock`).

## User impact

Opening a contract file in the editor shows what the contract promises that `TypR/` does not
define yet, on the `@name: T;` line. `typr check spec/<file>.spec.ty` prints
"TypR/ does not conform to it yet" with those findings and still exits 0 when the contract
itself is valid.
