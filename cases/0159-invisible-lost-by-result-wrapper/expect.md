# invisible-lost-by-result-wrapper

## Ce qui DEVRAIT se passer

Le wrapper `|> as.State()` redevient visible. `print()` et `compile_types()` d'un package écrit en TypR s'affichent deux fois.

Attendu : `FALSE`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
