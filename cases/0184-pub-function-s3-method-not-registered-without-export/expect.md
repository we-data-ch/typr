# pub-function-s3-method-not-registered-without-export

## Ce qui DEVRAIT se passer

Sans `#' @export` dans R/main.R (donc sans `S3method(ff,default)` dans NAMESPACE), le générique `ff` est exporté mais pas la méthode : l'appel via `lapply(x, ff)` ou depuis un autre package échoue avec `no applicable method`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
