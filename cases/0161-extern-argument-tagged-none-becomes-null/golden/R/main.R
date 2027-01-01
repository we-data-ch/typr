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
  typr_as_Generic()

print(from_int(base::nchar(erase(to_native(g("abc" |> typr_as_Character()))))))
