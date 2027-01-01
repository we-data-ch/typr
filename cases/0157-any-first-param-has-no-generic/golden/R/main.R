#' @include std.R
#' @include generic_functions.R
#' @include types.R

`ff` <- (function(x) {
  {
    x
  } |>
    identity()
}) |>
  as.Function85()

print(ff(1L |> as.Integer()))
