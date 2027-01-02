#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method twice numeric
`twice.numeric` <- (function(xs) {
  {
    xs * 2 |> typr_as_Number()
  } |>
    erase()
}) |>
  typr_as_Generic()

print(paste(
  "attributes:" |> typr_as_Character(),
  length({
    attributes(twice(1))
  })
))
