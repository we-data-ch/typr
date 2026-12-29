#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method twice function
`twice.function` <- (function(f) {
  {
    f(f(1L |> as.Integer()))
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method inc integer
`inc.integer` <- (function(x) {
  {
    x + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Function0()

print(twice(inc.integer))
