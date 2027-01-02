# foreign-default-method-not-registered

## Ce qui DEVRAIT se passer

Une valeur étrangère n'atteint que `show_it.default`. Sans `#' @export`, roxygen2 n'écrit pas `S3method(show_it,default)` et l'appel échoue hors du package (`no applicable method`). Proche du cas 0184.

Trouvé en portant `hms` en TypR (RENDU.md, E21).
