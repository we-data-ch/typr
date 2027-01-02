#' @include std.R
#' @include generic_functions.R
#' @include types.R

`size_of.integer.1` <- (function(a) {
  {
    "got two" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function0()

`size_of.integer.2` <- (function(a) {
  {
    "got three" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function1()

print(paste0(
  "first=" |> typr_as_Character(),
  size_of.integer.1(
    c(1L |> typr_as_Integer(), 2L |> typr_as_Integer()) |> identity()
  )
))
print(paste0(
  "second=" |> typr_as_Character(),
  size_of.integer.2(
    c(
      1L |> typr_as_Integer(),
      2L |> typr_as_Integer(),
      3L |> typr_as_Integer()
    ) |>
      identity()
  )
))
