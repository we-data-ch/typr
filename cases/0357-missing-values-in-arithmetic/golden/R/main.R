#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method double_all numeric
`double_all.numeric` <- (function(xs) {
  {
    -({
      xs * 2 |> typr_as_Number() + 1 |> typr_as_Number()
    })
  } |>
    erase()
}) |>
  typr_as_Generic()
#' @method double_all logical
`double_all.logical` <- `double_all.numeric`

#' @method big numeric
`big.numeric` <- (function(xs) {
  {
    xs > 1 |> typr_as_Number()
  } |>
    erase()
}) |>
  typr_as_Generic()
#' @method big logical
`big.logical` <- `big.numeric`

#' @method ints Union0
`ints.Union0` <- (function(a, b) {
  {
    a + b
  } |>
    typr_as_Union0()
}) |>
  typr_as_Function2()
#' @method ints integer
`ints.integer` <- `ints.Union0`
#' @method ints logical
`ints.logical` <- `ints.Union0`

print(double_all({
  c(1, NA, 3)
}))
print(big({
  c(1, NA, 3)
}))
print(ints(NA, 2L |> typr_as_Integer()))
