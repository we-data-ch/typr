#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method sign_of Union0
`sign_of.Union0` <- (function(d) {
  {
    if (from_bool(is.na(erase(to_native(d))))) {
      "missing" |> typr_as_Character()
    } else if (d > 0 |> typr_as_Number()) {
      "pos" |> typr_as_Character()
    } else {
      "neg" |> typr_as_Character()
    }
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()
#' @method sign_of logical
`sign_of.logical` <- `sign_of.Union0`
#' @method sign_of numeric
`sign_of.numeric` <- `sign_of.Union0`

#' @method both Union0
`both.Union0` <- (function(d) {
  {
    !from_bool(is.na(erase(to_native(d)))) && d > 1 |> typr_as_Number()
  } |>
    typr_as_Boolean()
}) |>
  typr_as_Generic()
#' @method both logical
`both.logical` <- `both.Union0`
#' @method both numeric
`both.numeric` <- `both.Union0`

print(paste(
  sign_of(1 |> typr_as_Number()),
  sign_of(NA),
  both(NA),
  both(2 |> typr_as_Number())
))
