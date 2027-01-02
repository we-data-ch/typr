#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @export
#' @rawNamespace S3method(base::seq, "hms")
`seq.hms` <- (function(x) {
  {
    "seq of hms" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function17()

#' @param v \code{[any, num]}
#' @param k \code{num}
#' @return \code{[any, num]}
#' @export
#' @method scale numeric
`scale.numeric` <- (function(v, k) {
  {
    v * k
  } |>
    erase()
}) |>
  typr_as_Generic()
