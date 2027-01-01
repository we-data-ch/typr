#' @include std.R
#' @include generic_functions.R
#' @include types.R

Point <- function(x, y, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  if (!missing(y)) {
    explicit[["y"]] <- y
  }
  x <- typr_spread_record(explicit, .spread)
  as.Point(x)
}
as.Point <- function(x) {
  if (!inherits(x, "Point")) {
    class(x) <- c("Point", "list")
  }
  x <- validate_Point(x)
  x <- validate(x)
  x
}
validate_Point <- function(x) {
  required_fields <- c("x", "y")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Point: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Point", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Point",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Point: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Point",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Point: field 'x' must not contain NA"
    )
  }
  if (!inherits(x[["y"]], "integer")) {
    typr_fail(
      "Point",
      "y",
      "wrong_class",
      "integer",
      class(x[["y"]])[1],
      "Validation failed for type Point: field 'y' must be of class integer"
    )
  }
  if (anyNA(x[["y"]])) {
    typr_fail(
      "Point",
      "y",
      "na",
      "integer",
      "NA",
      "Validation failed for type Point: field 'y' must not contain NA"
    )
  }
  x
}

`ps` <- typed_vec(
  Point(x = 1L |> as.Integer(), y = 2L |> as.Integer()),
  Point(x = 3L |> as.Integer(), y = 4L |> as.Integer()),
  dim = c(2)
) |>
  as.Array0()

#' @method shifted Array0
`shifted.Array0` <- (function(gs, k) {
  {
    map(
      gs,
      (function(p) {
        {
          p$x + k
        } |>
          as.Integer()
      }) |>
        as.Generic()
    )
  } |>
    identity()
}) |>
  as.Generic()

print(shifted(ps, 5L |> as.Integer()))
