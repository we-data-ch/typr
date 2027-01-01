# unknown-r-function-passes-typecheck

## Ce qui DEVRAIT se passer

`is_null` n'existe pas en base R ; le build réussit et l'appel échoue à l'exécution. Au moins un avertissement serait utile.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
