#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method rows data.frame
`rows.data.frame` <- (function(d) {
  {
    nrow(d)
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method via data.frame
`via.data.frame` <- (function(d) {
  {
    rows(typr_refine_length_range(d, 0, TRUE, Inf, FALSE, "TypR/main.ty:2"))
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

print(via(
  data.frame(
    a = c(4.5 |> typr_as_Number(), 5.5 |> typr_as_Number()) |> identity()
  ) |>
    typr_as_Generic()
))
