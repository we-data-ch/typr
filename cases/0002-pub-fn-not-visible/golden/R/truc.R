#' @include std.R
#' @include generic_functions.R
#' @include types.R
do <- function(x, ...) UseMethod("do")
truc <- new.env(parent = emptyenv())
local({
Object <- function(a, b, .spread = NULL) {
  explicit <- list()
  if (!missing(a)) explicit[["a"]] <- a
  if (!missing(b)) explicit[["b"]] <- b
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
  required_fields <- c("a", "b")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Object: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Object", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["a"]], "integer")) typr_fail("Object", "a", "wrong_class", "integer", class(x[["a"]])[1], "Validation failed for type Object: field 'a' must be of class integer")
  if (anyNA(x[["a"]])) typr_fail("Object", "a", "na", "integer", "NA", "Validation failed for type Object: field 'a' must not contain NA")
  if (!inherits(x[["b"]], "logical")) typr_fail("Object", "b", "wrong_class", "logical", class(x[["b"]])[1], "Validation failed for type Object: field 'b' must be of class logical")
  if (anyNA(x[["b"]])) typr_fail("Object", "b", "na", "logical", "NA", "Validation failed for type Object: field 'b' must not contain NA")
  x
}

# @case : public function defined
#' @method do Object
`do.Object` <- (function(self) {
self$b
} |> typr_as_Boolean()) |> typr_as_Generic()

truc$Object <- Object
truc$do.Object <- do.Object
registerS3method("do", "Object", do.Object)
})
truc$do <- do
do.Object <- truc$do.Object