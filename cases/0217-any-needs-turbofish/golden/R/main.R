#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method f integer
`f.integer` <- (function(x) {
  {
    x + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()

`v` <- 4L |> as.Integer() |> identity()

print(f.integer(typr_assert_type(
  v,
  "integer",
  "TypR/main.ty:3",
  "f<int>",
  by = "typr"
)))
`ok` <- c(1L |> as.Integer(), 2L |> as.Integer()) |> identity() |> as.Array0()

print(vapply(
  typr_unwrap(ok),
  function(.typr_x) {
    f.integer(typr_assert_type(
      .typr_x,
      "integer",
      "TypR/main.ty:5",
      "f<int>",
      by = "typr"
    ))
  },
  integer(1),
  USE.NAMES = FALSE
))
`bad` <- "a" |> as.Character() |> identity()

print(f.integer(typr_assert_type(
  bad,
  "integer",
  "TypR/main.ty:7",
  "f<int>",
  by = "typr"
)))
