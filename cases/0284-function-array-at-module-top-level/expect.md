# function-array-at-module-top-level

## Ce qui DEVRAIT se passer

Le projet doit afficher `11 20`.

Aujourd'hui le code passe le typage, puis R s'arrête au chargement du module sur
`objet 'f1' introuvable`. Dans un module, les génériques S3 (`f1 <- function(x, ...) UseMethod("f1")`)
sont émis à la fin du bloc, après `fs <- typed_vec(f1, f2, dim = c(2))` qui les lit.

Le même tableau dans `main.ty` fonctionne. Trouvé en implémentant
`rfcs/0000-call-array-of-functions.md` ; l'appel n'est pas en cause, `map` échoue aussi.
