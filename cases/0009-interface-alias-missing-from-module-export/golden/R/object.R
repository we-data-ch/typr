#' @include std.R
#' @include generic_functions.R
#' @include types.R
#' @include animation.R
get_object_by_id <- function(x, ...) UseMethod("get_object_by_id")
object <- new.env(parent = emptyenv())
local({
Animation <- animation$Animation

Id <- function(id, .spread = NULL) {
  explicit <- list()
  if (!missing(id)) explicit[["id"]] <- id
  x <- typr_spread_record(explicit, .spread)
  typr_as_Id(x)
}
typr_as_Id <- function(x) {
  if (!inherits(x, "Id")) class(x) <- c("Id", "list")
  x <- validate_Id(x)
  x <- validate(x)
  x
}
as.Id <- typr_as_Id
validate_Id <- function(x) {
  required_fields <- c("id")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Id: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Id", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["id"]], "character")) typr_fail("Id", "id", "wrong_class", "character", class(x[["id"]])[1], "Validation failed for type Id: field 'id' must be of class character")
  if (anyNA(x[["id"]])) typr_fail("Id", "id", "na", "character", "NA", "Validation failed for type Id: field 'id' must not contain NA")
  x
}

Object <- function(id, .spread = NULL) {
  explicit <- list()
  if (!missing(id)) explicit[["id"]] <- id
  x <- typr_spread_record(explicit, .spread)
  typr_as_Object(x)
}
typr_as_Object <- function(x) {
  if (!inherits(x, "Object")) class(x) <- c("Object", "list")
  x <- validate_Object(x)
  x <- validate(x)
  x
}
as.Object <- typr_as_Object
validate_Object <- function(x) {
  required_fields <- c("id")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Object: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Object", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["id"]], "character")) typr_fail("Object", "id", "wrong_class", "character", class(x[["id"]])[1], "Validation failed for type Object: field 'id' must be of class character")
  if (anyNA(x[["id"]])) typr_fail("Object", "id", "na", "character", "NA", "Validation failed for type Object: field 'id' must not contain NA")
  x
}

#' @method get_object_by_id Array0
`get_object_by_id.Array0` <- (function(objects) {
NA
} |> typr_as_Object()) |> typr_as_Generic()

object$Id <- Id
object$Object <- Object
object$get_object_by_id.Array0 <- get_object_by_id.Array0
registerS3method("get_object_by_id", "Array0", get_object_by_id.Array0)
})
object$get_object_by_id <- get_object_by_id
get_object_by_id.Array0 <- object$get_object_by_id.Array0