# `match` takes any expression as its target

`match pick(n) { ... }`, `match n + 1 { ... }`, `match p$c { ... }`, pipes, `if` and nested
`match` must parse, type-check and run. Before, the parser only accepted a variable or a
parenthesised/braced block, and dropped anything else.

The target is evaluated once (`match_val__ <- <expr>`).
