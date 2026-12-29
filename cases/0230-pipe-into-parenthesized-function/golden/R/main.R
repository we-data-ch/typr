#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method inc integer
`inc.integer` <- (function(x) {
  {
    x + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()

print(inc(5L |> as.Integer()))
