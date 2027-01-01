# return-value-tagged-with-typr-classes

## Ce qui DEVRAIT se passer

Le résultat est enveloppé par `|> as.State()` (ou `as.Generic()` si le retour est `T`). Une bibliothèque runtime ne peut donc pas rendre une valeur R inchangée (`identical(validate(x), x)` est faux).

Attendu : une façon de retourner la valeur sans tags (annotation du type `#! plain`, ou pas de tag pour un retour `Any`).

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
