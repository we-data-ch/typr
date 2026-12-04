#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method f default
`f.default` <- (function(x) {
  {
    invisible(x)
  } |>
    identity()
}) |>
  as.Generic()

`w` <- withVisible(f(5L |> as.Integer()))

print(w[["visible" |> as.Character()]])
