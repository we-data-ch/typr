# c-with-variable-argument-fails-typecheck

## Ce qui DEVRAIT se passer

`c` concatène des valeurs de même type, qu'elles soient des littéraux ou des variables. Ainsi, `c(x, "b")` avec `x: Any` est accepté et produit un vecteur de type `[Any]`. Des valeurs de types statiquement incompatibles restent refusées.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
