#' @include std.R
#' @include generic_functions.R
#' @include types.R
scene <- new.env(parent = emptyenv())
local({
Scene <- function(kind, .spread = NULL) {
  explicit <- list()
  if (!missing(kind)) explicit[["kind"]] <- kind
  x <- typr_spread_record(explicit, .spread)
  as.Scene(x)
}
as.Scene <- function(x) {
  if (!inherits(x, "Scene")) class(x) <- c("Scene", "list")
  x <- validate_Scene(x)
  x <- validate(x)
  x
}
validate_Scene <- function(x) {
  required_fields <- c("kind")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    stop(paste0("Validation failed for type Scene: missing fields: ", paste(missing_fields, collapse = ", ")))
  }
  if (!inherits(x[["kind"]], "character")) stop("Validation failed for type Scene: field 'kind' must be of class character")
  if (anyNA(x[["kind"]])) stop("Validation failed for type Scene: field 'kind' must not contain NA")
  x
}
`new` <- (function() {
Scene(kind = "scene" |> as.Character())
}) |> as.Generic()

scene$Scene <- Scene
scene$new <- new
})