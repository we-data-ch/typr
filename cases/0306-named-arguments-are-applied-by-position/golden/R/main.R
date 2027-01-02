#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method minus2 integer
`minus2.integer` <- (function(alpha, beta) {
  {
    alpha - beta
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function0()

print(paste0(
  "res=" |> typr_as_Character(),
  minus2(100L |> typr_as_Integer(), 3L |> typr_as_Integer())
))
