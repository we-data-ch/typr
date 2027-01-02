#' @include std.R
#' @include generic_functions.R
#' @include types.R
scene <- new.env(parent = emptyenv())
local({
Scene <- function(kind, .spread = NULL) {
  explicit <- list()
  if (!missing(kind)) explicit[["kind"]] <- kind
  x <- typr_spread_record(explicit, .spread)
  typr_as_Scene(x)
}
typr_as_Scene <- function(x) {
  if (!inherits(x, "Scene")) class(x) <- c("Scene", "list")
  x <- validate_Scene(x)
  x <- validate(x)
  x
}
as.Scene <- typr_as_Scene
validate_Scene <- function(x) {
  required_fields <- c("kind")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Scene: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Scene", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["kind"]], "character")) typr_fail("Scene", "kind", "wrong_class", "character", class(x[["kind"]])[1], "Validation failed for type Scene: field 'kind' must be of class character")
  if (anyNA(x[["kind"]])) typr_fail("Scene", "kind", "na", "character", "NA", "Validation failed for type Scene: field 'kind' must not contain NA")
  x
}

`new` <- (function() {
Scene(kind = "scene" |> typr_as_Character())
}) |> typr_as_Generic()

scene$Scene <- Scene
scene$new <- new
})