#' @include std.R
#' @include generic_functions.R
#' @include types.R

#! coerce
Batch <- function(xs, .spread = NULL) {
  explicit <- list()
  if (!missing(xs)) {
    explicit[["xs"]] <- xs
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Batch(x)
}
typr_as_Batch <- function(x) {
  if (!inherits(x, "Batch")) {
    class(x) <- c("Batch", "list")
  }
  x <- validate_Batch(x)
  x <- validate(x)
  x
}
as.Batch <- typr_as_Batch
validate_Batch <- function(x) {
  required_fields <- c("xs")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Batch: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Batch", missing, "missing_field", missing, "missing", message)
  }
  v1 <- typr_atomic(x[["xs"]])
  if (length(v1) > 0) {
    if (
      !(is.integer(v1) ||
        (is.numeric(v1) && all(v1 == trunc(v1), na.rm = TRUE)))
    ) {
      typr_fail(
        "Batch",
        "xs",
        "wrong_class",
        "integer",
        class(v1)[1],
        "Validation failed for type Batch: field 'xs' must be of class integer"
      )
    }
    if (anyNA(v1)) {
      typr_fail(
        "Batch",
        "xs",
        "na",
        "integer",
        "NA",
        "Validation failed for type Batch: field 'xs' must not contain NA"
      )
    }
  }
  x
}
coerce_Batch <- function(x) {
  if (!is.null(x[["xs"]]) && !is.na(x[["xs"]][1])) {
    x[["xs"]] <- typr_coerce_each(x[["xs"]], typr_coerce_int, "Batch", "xs")
  }
  typr_as_Batch(x)
}
