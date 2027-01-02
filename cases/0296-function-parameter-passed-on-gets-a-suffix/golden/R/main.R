#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method apply_to integer
`apply_to.integer` <- (function(val, fun) {
  {
    fun(val)
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method forward integer
`forward.integer` <- (function(val, inner) {
  {
    apply_to(val, inner) + 1L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method inc integer
`inc.integer` <- (function(x) {
  {
    x + 1L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function0()

print(paste(
  "forward" |> typr_as_Character(),
  forward(3L |> typr_as_Integer(), inc.integer)
))
