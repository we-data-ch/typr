#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method quadratic numeric
`quadratic.numeric` <- (function(x1, x2) {
  {
    struct(
      list(
        1 |> typr_as_Number(),
        -{
          x1 + x2
        },
        {
          x1 * x2
        }
      ),
      'Tuple'
    ) |>
      typr_as_Tuple0()
  } |>
    typr_as_Tuple0()
}) |>
  typr_as_Generic()

#' @method sq numeric
`sq.numeric` <- (function(x) {
  {
    x * x
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

`n` <- 2L |> typr_as_Integer()

`v` <- c(
  10L |> typr_as_Integer(),
  20L |> typr_as_Integer(),
  30L |> typr_as_Integer(),
  40L |> typr_as_Integer()
) |>
  identity()

#' @method minus numeric
`minus.numeric` <- (function(x) {
  {
    -x
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

print(quadratic(2 |> typr_as_Number(), 3 |> typr_as_Number()))
print(minus(4 |> typr_as_Number()))
print(`*`(-n, 3L |> typr_as_Integer()))
print(`-`(3L |> typr_as_Integer(), -n))
print(-(sq(3 |> typr_as_Number())))
print(seq(-n, 2L |> typr_as_Integer(), 1L |> typr_as_Integer()))
print(v[[length(v) + 1L - n]])
print(v[
  -({
    seq(
      1L |> typr_as_Integer(),
      3L |> typr_as_Integer(),
      1L |> typr_as_Integer()
    )
  })
])
