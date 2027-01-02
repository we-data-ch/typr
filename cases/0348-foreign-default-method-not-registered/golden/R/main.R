#' @include std.R
#' @include generic_functions.R
#' @include types.R

Hms <- Foreign
#' @param x \code{Hms}
#' @return \code{char}
#' @export
#' @method show_it Foreign0
`show_it.Foreign0` <- (function(x) {
  {
    "hms" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()
#' @param x \code{Hms}
#' @return \code{char}
#' @export
#' @method show_it default
`show_it.default` <- `show_it.Foreign0`
