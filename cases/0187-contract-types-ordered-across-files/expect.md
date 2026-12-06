# contract types are ordered by dependency, not by file name

`spec/circle.spec.ty` declares `type Circle <- list { id: char, position: Coords };`,
`spec/coords.spec.ty` declares `Coords`. Contract files are read in path order, so `Circle` was
type-checked before `Coords` existed: "Alias Coords not defined in this scope", although each
type is declared exactly once in `spec/`.

Expected: `typr check` passes. The contract's types are woven before `TypR/` in dependency
order (a type after the types it names); the order of the files says nothing about it.

Where: `conformance::in_dependency_order`, used by `weave` and `standalone`.
