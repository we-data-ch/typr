#' @include std.R
#' @include generic_functions.R
#' @include types.R

`kind.integer.1` <- (function(a) {
  {
    "got scalar" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function0()

`kind.integer.2` <- (function(a) {
  {
    "got vector" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function1()

print(paste0(
  "first=" |> typr_as_Character(),
  kind.integer.1(1L |> typr_as_Integer())
))
print(paste0(
  "second=" |> typr_as_Character(),
  kind.integer.2(
    c(
      1L |> typr_as_Integer(),
      2L |> typr_as_Integer(),
      3L |> typr_as_Integer()
    ) |>
      identity()
  )
))
