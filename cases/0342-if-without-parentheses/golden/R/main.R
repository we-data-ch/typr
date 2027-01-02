#' @include std.R
#' @include generic_functions.R
#' @include types.R

`val` <- 3L |> typr_as_Integer()

`res` <- if (val > 2L |> typr_as_Integer()) {
  "big" |> typr_as_Character()
} else {
  "small" |> typr_as_Character()
}

print(res)
