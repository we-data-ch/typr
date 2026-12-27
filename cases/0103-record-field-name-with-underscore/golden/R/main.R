#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pt <- function(x_y, .spread = NULL) {
  explicit <- list()
  if (!missing(x_y)) {
    explicit[["x_y"]] <- x_y
  }
  x <- typr_spread_record(explicit, .spread)
  as.Pt(x)
}
as.Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "list")
  }
  x <- validate_Pt(x)
  x <- typr_validate(x)
  x
}
validate_Pt <- function(x) {
  required_fields <- c("x_y")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pt", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x_y"]], "integer")) {
    typr_fail(
      "Pt",
      "x_y",
      "wrong_class",
      "integer",
      class(x[["x_y"]])[1],
      "Validation failed for type Pt: field 'x_y' must be of class integer"
    )
  }
  if (anyNA(x[["x_y"]])) {
    typr_fail(
      "Pt",
      "x_y",
      "na",
      "integer",
      "NA",
      "Validation failed for type Pt: field 'x_y' must not contain NA"
    )
  }
  x
}

`p` <- Pt(x_y = 1L |> as.Integer())

`r` <- list(a_b = 2L |> as.Integer()) |> as.Record0()

print(`+`(p[["x_y", exact = TRUE]], r[["a_b", exact = TRUE]]))
