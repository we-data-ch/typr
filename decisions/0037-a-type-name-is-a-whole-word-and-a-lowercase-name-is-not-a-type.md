+++
title = "A type name is a whole word, and a lowercase name is not a type"
status = "accepted"
date = "2026-11-26"
tags = ["type-system", "parser"]
docs = ["crates/typr-core/src/processes/parsing/types.rs", "crates/typr-core/src/processes/type_checking/let_expression.rs"]
+++

## Context

`type Fab <- fab;` and a field `strin` were accepted: a lowercase identifier became a `Type::Variable`, which the checker did not verify. Type keywords were recognized as prefixes (`Anyway` read as `Any`, `interval` read as `int`), and `int foo bar` read as `int`. See cases 0141, 0142 and 0143.

## Decision

- A reserved type word is recognized only when followed by a word boundary (`keyword` in `parsing/types.rs`).
- The official synonyms are `integer` (`int`), `numeric` (`num`), `character` (`char`), `logical`, `logic` and `boolean` (`bool`).
- A lowercase name is a type only as a module prefix (`geo$Meters`). Elsewhere, the checker emits T057.
- Two types with no operator between them are a syntax error (S025), fatal to the build.

## Alternatives considered

- Remove the long R names: they worked by accident and are familiar to R users.
- Reserve all lowercase names in the parser: `Type::Variable` is still needed for the module prefix.

## Consequences

Code that used to pass silently is now rejected, notably `number` and `string`, which were read as `num` or fell back to an unknown type. A new type keyword must go through `keyword` and appear in the syntax manifest. Known limitation: the interface of a `Name@A` bound is not checked by `collect_undefined_aliases`, including tests and a `typr-mcp` example that use undeclared interfaces.
