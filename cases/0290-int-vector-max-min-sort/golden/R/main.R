#' @include std.R
#' @include generic_functions.R
#' @include types.R

`xs` <- c(3L |> as.Integer(), 1L |> as.Integer(), 2L |> as.Integer()) |>
  identity() |>
  identity()

`hi` <- max(xs) |> as.Integer()

`lo` <- min(xs) |> as.Integer()

`ordered` <- sort(xs) |> identity()

print(paste("hi" |> as.Character(), hi, "lo" |> as.Character(), lo))
print(ordered)
print(paste(
  "cmp" |> as.Character(),
  compare(1L |> as.Integer(), 2L |> as.Integer()),
  eq(2L |> as.Integer(), 2L |> as.Integer())
))
Point <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  as.Point(x)
}
as.Point <- function(x) {
  if (!inherits(x, "Point")) {
    class(x) <- c("Point", "Ord", "list")
  }
  x <- validate_Point(x)
  x <- validate(x)
  x
}
validate_Point <- function(x) {
  required_fields <- c("x")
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
  x
}

#' @method compare Point
`compare.Point` <- (function(a, b) {
  {
    if (a$x < b$x) {
      0L |> as.Integer() - 1L |> as.Integer()
    } else if (a$x > b$x) {
      1L |> as.Integer()
    } else {
      0L |> as.Integer()
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

`ps` <- typed_vec(
  Point(x = 2L |> as.Integer()),
  Point(x = 3L |> as.Integer()),
  Point(x = 1L |> as.Integer()),
  dim = c(3)
) |>
  as.Array2() |>
  as.Generic()

`big` <- max(ps) |> as.Point()

`small` <- min(ps) |> as.Point()

`sp` <- sort(ps) |> as.Generic()

print(paste("big" |> as.Character(), big$x, "small" |> as.Character(), small$x))
print(sp)
