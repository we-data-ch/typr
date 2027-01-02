#' @include std.R
#' @include generic_functions.R
#' @include types.R

`_x` <- 3L |> typr_as_Integer()

#' @method _inc integer
`_inc.integer` <- (function(a) {
  {
    a + 1L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function0()

print(`_inc`(`_x`))
