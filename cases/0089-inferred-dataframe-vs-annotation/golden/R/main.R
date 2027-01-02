#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method total data.frame
`total.data.frame` <- (function(sales) {
  {
    sum(sales$units * sales$price)
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

`sales` <- data.frame(
  units = c(
    1 |> typr_as_Number(),
    2 |> typr_as_Number(),
    3 |> typr_as_Number()
  ),
  price = c(5 |> typr_as_Number(), 6 |> typr_as_Number(), 7 |> typr_as_Number())
) |>
  typr_as_Array0()

total(sales)
