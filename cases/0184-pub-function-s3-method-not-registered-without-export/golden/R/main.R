#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @param x \code{T}
#' @return \code{T}
#' @export
#' @method ff default
`ff.default` <- (function(x) {
  {
    x
  } |>
    as.Generic()
}) |>
  as.Generic()
