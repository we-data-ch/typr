#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method or_null Union0
`or_null.Union0` <- (function(a) {
  {
    "null ok" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function0()
#' @method or_null NULL
`or_null.NULL` <- `or_null.Union0`
#' @method or_null integer
`or_null.integer` <- `or_null.Union0`

#' @method or_na Union1
`or_na.Union1` <- (function(a) {
  {
    "na ok" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function1()
#' @method or_na integer
`or_na.integer` <- `or_na.Union1`
#' @method or_na logical
`or_na.logical` <- `or_na.Union1`

print(paste0("first=" |> typr_as_Character(), or_null(NULL)))
print(paste0("second=" |> typr_as_Character(), or_na(NA)))
