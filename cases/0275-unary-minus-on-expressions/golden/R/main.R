#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method quadratic numeric
`quadratic.numeric` <- (function(x1, x2) {
  {
    struct(
      list(
        1 |> as.Number(),
        -{
          x1 + x2
        },
        {
          x1 * x2
        }
      ),
      'Tuple'
    ) |>
      as.Tuple0()
  } |>
    as.Tuple0()
}) |>
  as.Generic()

#' @method sq numeric
`sq.numeric` <- (function(x) {
  {
    x * x
  } |>
    as.Number()
}) |>
  as.Generic()

`n` <- 2L |> as.Integer()

`v` <- c(
  10L |> as.Integer(),
  20L |> as.Integer(),
  30L |> as.Integer(),
  40L |> as.Integer()
) |>
  identity()

#' @method minus numeric
`minus.numeric` <- (function(x) {
  {
    -x
  } |>
    as.Number()
}) |>
  as.Generic()

print(quadratic(2 |> as.Number(), 3 |> as.Number()))
print(minus(4 |> as.Number()))
print(`*`(-n, 3L |> as.Integer()))
print(`-`(3L |> as.Integer(), -n))
print(-(sq(3 |> as.Number())))
print(seq(-n, 2L |> as.Integer(), 1L |> as.Integer()))
print(v[[length(v) + 1L - n]])
print(v[
  -({
    seq(1L |> as.Integer(), 3L |> as.Integer(), 1L |> as.Integer())
  })
])
