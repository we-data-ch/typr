# std-stub-masks-zero-arg-base-function

## Ce qui DEVRAIT se passer

`globalenv <- function(x, ...) UseMethod('globalenv', x)` : sans argument, `x` est manquant. Idem `loadedNamespaces()`. Attendu : `[1] "environment"`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
