#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @param x \code{int}
#' @return \code{int}
#' @export
#' @method ff integer
`ff.integer` <- (function(x) {
  {
    x
  } |>
    as.Integer()
}) |>
  as.Generic()
