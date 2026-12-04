# function-params-have-no-variadic

## Ce qui DEVRAIT se passer

Impossible d'écrire `construct(type, ...)`. Les signatures `@f: (...Any) -> T` acceptent `...`, pas les définitions.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
