# extern-argument-tagged-none-becomes-null

## Ce qui DEVRAIT se passer

`as.State` ajoute `None` ; `to_native.None <- function(x) NULL` (std.R) efface alors la valeur. `to_native.State` appelle aussi `get.State` qui fait `x$value` sur un vecteur atomique.

Attendu : `[1] 3`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
