# a module import in a contract file is T067, not a module of TypR/ to read

`spec/circle.spec.ty` starts with `mod coords;` and `use coords::Coords;`. Modules are resolved
in `TypR/`, so the compiler tried to read `TypR/coords.ty`: `typr check spec/circle.spec.ty`
panicked with "Can't read module file '…/TypR/coords.ty'", and the LSP reported every imported
name as an undefined variable. Seen in a real project whose `spec/` held the whole program.

Expected: each import is `T067` ("`mod coords` imports a module in a contract file"), at the
import, and nothing is read from `TypR/`. A contract file holds types, `@name: type;`
signatures and `Test {}` blocks; it sees the types of the other contract files without
importing them.

Where: `conformance::split` (core) reports the import; the CLI (`contracts::load`,
`engine::parse_code_unexpanded`) and the LSP (`contracts::is_contract`) parse a contract file
without expanding its imports. See decision 0050 and `rfcs/0037-project-ledger.md`.
