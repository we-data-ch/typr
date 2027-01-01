#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method f1 integer
`f1.integer` <- (function(x) {
  {
    x + 1L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method f2 integer
`f2.integer` <- (function(y) {
  {
    y * 2L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

`fs` <- typed_vec(f1, f2, dim = c(2)) |> typr_as_Array0()

`r` <- typr_call_each(fs, 10L |> typr_as_Integer()) |> identity()

print(r)
#' @method add integer
`add.integer` <- (function(x, y) {
  {
    x + y
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function0()

#' @method mul integer
`mul.integer` <- (function(x, y) {
  {
    x * y
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function0()

`ops` <- typed_vec(add, mul, dim = c(2)) |> typr_as_Array1()

print(typr_call_each(ops, 10L |> typr_as_Integer(), 3L |> typr_as_Integer()))
# the array argument is passed whole
#' @method total integer
`total.integer` <- (function(v) {
  {
    sum(v)
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method first integer
`first.integer` <- (function(v) {
  {
    v[[1L |> typr_as_Integer()]]
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

`stats` <- typed_vec(total, first, dim = c(2)) |> typr_as_Array3()

print(typr_call_each(
  stats,
  c(
    1L |> typr_as_Integer(),
    2L |> typr_as_Integer(),
    3L |> typr_as_Integer()
  ) |>
    identity()
))
# through a parameter
#' @method app integer
`app.integer` <- (function(x, gs) {
  {
    typr_call_each(gs, x)
  } |>
    identity()
}) |>
  typr_as_Generic()

print(app(5L |> typr_as_Integer(), fs))
# the argument is evaluated once
#' @method noisy integer
`noisy.integer` <- (function(x) {
  {
    print("evaluated" |> typr_as_Character())
    x
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

print(typr_call_each(fs, noisy(20L |> typr_as_Integer())))
# composite results
Point <- function(x, y, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  if (!missing(y)) {
    explicit[["y"]] <- y
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Point(x)
}
typr_as_Point <- function(x) {
  if (!inherits(x, "Point")) {
    class(x) <- c("Point", "list")
  }
  x <- validate_Point(x)
  x <- validate(x)
  x
}
as.Point <- typr_as_Point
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

#' @method on_x integer
`on_x.integer` <- (function(n) {
  Point(x = n, y = 0L |> typr_as_Integer())
}) |>
  typr_as_Generic()

#' @method on_y integer
`on_y.integer` <- (function(n) {
  Point(x = 0L |> typr_as_Integer(), y = n)
}) |>
  typr_as_Generic()

`axes` <- typed_vec(on_x, on_y, dim = c(2)) |> typr_as_Array5()

`points` <- typr_call_each(axes, 7L |> typr_as_Integer()) |> typr_as_Generic()

print(map(
  points,
  (function(p) {
    {
      p$x
    } |>
      typr_as_Integer()
  }) |>
    typr_as_Generic()
))
