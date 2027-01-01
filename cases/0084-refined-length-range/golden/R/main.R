#' @include std.R
#' @include generic_functions.R
#' @include types.R

# Range bounds: `length(> 0)`, `(>= 0)`. Checked where unproven, absent where proven.
#' @method first integer
`first.integer` <- (function(v) {
  {
    v[[1L |> typr_as_Integer()]]
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method nonneg numeric0
`nonneg.numeric0` <- (function(x) {
  {
    x
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

#' @method narrowed integer
`narrowed.integer` <- (function(v) {
  {
    if (length(v) > 0L |> typr_as_Integer()) {
      first(v)
    } else {
      0L |> typr_as_Integer()
    }
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method unchecked integer
`unchecked.integer` <- (function(v) {
  {
    first(typr_refine_length_range(v, 0, TRUE, Inf, FALSE, "TypR/main.ty:7"))
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method sized integer
`sized.integer` <- (function(v) {
  {
    first(v)
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method scalar numeric
`scalar.numeric` <- (function(n) {
  {
    nonneg(typr_refine_value(n, 0, FALSE, Inf, FALSE, "TypR/main.ty:9"))
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()
