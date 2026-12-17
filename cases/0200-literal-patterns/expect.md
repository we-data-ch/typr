# literal-patterns

## What should happen

`match` accepts integer, number, string and boolean literals (rfcs/0000-literal-patterns.md).
`true` and `false` used to be read as variable names: the program type checked and the emitted R
did not parse. Each literal must now emit an `isTRUE(match_val__ == ...)` test, and an exhaustive
match without catch-all must end with an explicit `stop`.
