#' @include std.R
#' @include generic_functions.R
#' @include types.R
get_object_by_id <- function(x, ...) UseMethod("get_object_by_id")
animate <- function(x, ...) UseMethod("animate")
object <- new.env(parent = emptyenv())
local({
Object <- function(id, .spread = NULL) {
  explicit <- list()
  if (!missing(id)) explicit[["id"]] <- id
  x <- typr_spread_record(explicit, .spread)
  as.Object(x)
}
as.Object <- function(x) {
  if (!inherits(x, "Object")) class(x) <- c("Object", "list")
  x <- validate_Object(x)
  x <- validate(x)
  x
}
validate_Object <- function(x) {
  required_fields <- c("id")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    stop(paste0("Validation failed for type Object: missing fields: ", paste(missing_fields, collapse = ", ")))
  }
  if (!inherits(x[["id"]], "character")) stop("Validation failed for type Object: field 'id' must be of class character")
  if (anyNA(x[["id"]])) stop("Validation failed for type Object: field 'id' must not contain NA")
  x
}
#' @method get_object_by_id Array0
`get_object_by_id.Array0` <- (function(objects) {
NA
}) |> as.Generic()

#' @method animate Object
`animate.Object` <- (function(self, animation) {
NA
}) |> as.Generic()

object$Object <- Object
object$get_object_by_id.Array0 <- get_object_by_id.Array0
registerS3method("get_object_by_id", "Array0", get_object_by_id.Array0)
object$animate.Object <- animate.Object
registerS3method("animate", "Object", animate.Object)
})
object$get_object_by_id <- get_object_by_id
get_object_by_id.Array0 <- object$get_object_by_id.Array0
object$animate <- animate
animate.Object <- object$animate.Object