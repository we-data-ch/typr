#' @include std.R
#' @include generic_functions.R
#' @include types.R

`join2.integer.integer` <- (function(a, b) {
  {
    "got int" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function0()

`join2.integer.character` <- (function(a, b) {
  {
    "got char" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function1()

print(paste0(
  "first=" |> typr_as_Character(),
  join2.integer.integer(1L |> typr_as_Integer(), 2L |> typr_as_Integer())
))
print(paste0(
  "second=" |> typr_as_Character(),
  join2.integer.character(1L |> typr_as_Integer(), "x" |> typr_as_Character())
))
