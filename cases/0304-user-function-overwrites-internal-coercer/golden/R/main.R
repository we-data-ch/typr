#' @include std.R
#' @include generic_functions.R
#' @include types.R

Frame <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Frame(x)
}
typr_as_Frame <- function(x) {
  if (!inherits(x, "Frame")) {
    class(x) <- c("Frame", "list")
  }
  x <- validate_Frame(x)
  x <- validate(x)
  x
}
validate_Frame <- function(x) {
  required_fields <- c("x")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Frame: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Frame", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Frame",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Frame: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Frame",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Frame: field 'x' must not contain NA"
    )
  }
  x
}

#' @method as Frame
`as.Frame` <- (function(a) {
  {
    2L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

`fr` <- Frame(x = 41L |> typr_as_Integer())

print(paste0("x=" |> typr_as_Character(), fr$x))
