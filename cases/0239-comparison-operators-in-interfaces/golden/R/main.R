#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method largest Lt
`largest.Lt` <- (function(a, b) {
  {
    if (a < b) {
      b
    } else {
      a
    }
  } |>
    as.Lt()
}) |>
  as.Generic()
#' @method largest default
`largest.default` <- `largest.Lt`

#' @method same Same
`same.Same` <- (function(a, b) {
  {
    a == b
  } |>
    as.Boolean()
}) |>
  as.Generic()
#' @method same default
`same.default` <- `same.Same`

`ok` <- `&&`(
  largest(2L |> as.Integer(), 3L |> as.Integer()) == 3L |> as.Integer(),
  same("a" |> as.Character(), "a" |> as.Character())
)

if (ok) {
  {
    print("comparison bounds ok" |> as.Character())
  }
}
