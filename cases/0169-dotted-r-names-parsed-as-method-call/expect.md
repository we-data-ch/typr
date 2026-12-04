# dotted-r-names-parsed-as-method-call

## Ce qui DEVRAIT se passer

Aucune façon naturelle d'appeler `is.null`, `as.integer`, `do.call`… Il faut des backticks et une déclaration `@`. Attendu : soit un message qui l'explique, soit une résolution vers la fonction R.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
