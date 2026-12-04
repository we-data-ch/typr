# a definition that differs from its contract signature is rejected

`spec/distance.spec.ty` promises `@distance: (Meters, Meters) -> int;`, `TypR/main.ty` defines
`distance` with one parameter: T066, reported at the contract. A missing definition is T065, a
definition in a contract file T063, a contract type declared again in `TypR/` T064.

Voir `rfcs/0037-project-ledger.md`, « Contract files and conformance ».
