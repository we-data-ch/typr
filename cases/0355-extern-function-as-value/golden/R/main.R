#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method apply_to character
`apply_to.character` <- (function(x, k) {
  {
    k(x)
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()

print(paste0(
  "<" |> typr_as_Character(),
  apply_to(" a " |> typr_as_Character(), base::trimws),
  ">" |> typr_as_Character()
))
