# std-system2-requires-stdin

## Ce qui DEVRAIT se passer

`system2.default <- function(command, args, stdout, stderr, stdin, ...)` : l'appel standard `system2(cmd, args, stdout = TRUE)` échoue avec `argument "stdin" is missing`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
