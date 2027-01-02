#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method ratio integer
`ratio.integer` <- (function(aa, bb) {
  {
    aa / bb
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

print(`+`(
  ratio(7L |> typr_as_Integer(), 2L |> typr_as_Integer()),
  1000 |> typr_as_Number()
))
print(`+`(
  `%/%`(7L |> typr_as_Integer(), 2L |> typr_as_Integer()),
  2000L |> typr_as_Integer()
))
