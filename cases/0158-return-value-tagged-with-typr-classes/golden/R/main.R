#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method ff default
`ff.default` <- (function(x) {
  {
    x
  } |>
    identity()
}) |>
  as.Generic()

print(class(ff("a" |> as.Character())))
