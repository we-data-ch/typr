#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method double_all numeric
`double_all.numeric` <- (function(xs) {
  {
    xs * 2 |> typr_as_Number()
  } |>
    erase()
}) |>
  typr_as_Generic()
#' @method double_all logical
`double_all.logical` <- `double_all.numeric`

`free` <- c(1 |> typr_as_Number(), NA) |> identity()

`sized` <- c(NA, 4L |> typr_as_Integer(), 5L |> typr_as_Integer()) |>
  identity() |>
  identity()

print(double_all(free))
print(sized + 1L |> typr_as_Integer())
print(double_all(c(NA, NA) |> identity()))
print(c("a" |> typr_as_Character(), NA) |> identity())
