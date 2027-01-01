#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method g default
`g.default` <- (function(x) {
  {
    x
  } |>
    identity()
}) |>
  as.Generic()

print(from_int(base::nchar(erase(to_native(g("abc" |> as.Character()))))))
