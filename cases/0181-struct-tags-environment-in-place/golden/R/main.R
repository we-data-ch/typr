#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method g default
`g.default` <- (function(e) {
  {
    e
  } |>
    identity()
}) |>
  as.Generic()

`e` <- base::`new.env`()

`r` <- g(e)

print(class(e))
