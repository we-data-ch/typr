Pour les primitives S3 internes (`names`, `dim`, `dimnames`, `length`, `lengths`), `generic_functions.R`
émettait `#' @export` + `names <- function(x, ...) UseMethod('names', x)`, puis en fin de fichier
`names <- base::names` pour ne pas priver `names(<data.frame>)` de son dispatch interne.

Après `pkgload::load_all()`, `names` désigne donc la primitive `base` (`typeof == "builtin"`).
roxygen2 (`add_s3_metadata`) fait alors `class(val) <- c("s3generic", "function")` sur la valeur de
`names` : « cannot set an attribute on a 'builtin' », et `typr test` / `devtools::document()` meurent.

Attendu : aucun stub ni restauration pour ces primitives ; `names`/`dim` se résolvent directement vers
`base`, dont le dispatch interne fonctionne (`@run` : `names(d)` imprime `"a" "b" "c"`).

Code : `is_internal_generic_primitive` (`crates/typr-cli/src/r_name_lint.rs`), filtre dans
`write_header` (`crates/typr-cli/src/project.rs`). Prolonge le cas 0126.
