#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method f1 integer
`f1.integer` <- (function(x) {
  {
    x + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Function1()

#' @method app Function1
`app.Function1` <- (function(f, x) {
  {
    f(x)
  } |>
    as.Integer()
}) |>
  as.Generic()

`r` <- app(f1.integer, 10L |> as.Integer())

print(r)
