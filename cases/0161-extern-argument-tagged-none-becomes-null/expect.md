# extern-argument-tagged-none-becomes-null

## Ce qui DEVRAIT se passer

`as.State` ajoute `None` ; `to_native.None <- function(x) NULL` (std.R) efface alors la valeur. `to_native.State` appelle aussi `get.State` qui fait `x$value` sur un vecteur atomique.

Attendu : `3` (un entier encadré s'imprime nu, cas 0112) et aucun `as.State` sur le retour `Any`. Le repro donnait déjà `3` grâce à `erase()` (RFC 0033) ; le défaut restant était le tag lui-même.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
