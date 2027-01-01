#' @include std.R
#' @include generic_functions.R
#' @include types.R

# A generic base keeps its refinements: `[#N, T] & length(> 0)` is checked like `[int] & length(> 0)`.
#' @method first Array0
`first.Array0` <- (function(v) {
  {
    v[[1L |> typr_as_Integer()]]
  } |>
    typr_as_Generic()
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
    first(typr_refine_length_range(v, 0, TRUE, Inf, FALSE, "TypR/main.ty:6"))
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method sized character
`sized.character` <- (function(v) {
  {
    first(v)
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()
