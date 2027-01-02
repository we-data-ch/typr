#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method size Array0
`size.Array0` <- (function(x) {
  {
    length(x)
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()
#' @method size logical
`size.logical` <- `size.Array0`
#' @method size numeric
`size.numeric` <- `size.Array0`

print(size(
  c(1 |> typr_as_Number(), 2 |> typr_as_Number(), 3 |> typr_as_Number()) |>
    identity()
))
