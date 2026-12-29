#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method mconcat Monoid
`mconcat.Monoid` <- (function(m, v) {
  {
    fold(v, m[["empty", exact = TRUE]], m[["combine", exact = TRUE]])
  } |>
    as.Generic()
}) |>
  as.Generic()

`int_sum` <- list(
  empty = 0L |> as.Integer(),
  combine = (function(a, b) {
    {
      a + b
    } |>
      as.Integer()
  }) |>
    as.Function0()
) |>
  as.Generic() |>
  as.Monoid()

`int_prod` <- list(
  empty = 1L |> as.Integer(),
  combine = (function(a, b) {
    {
      a * b
    } |>
      as.Integer()
  }) |>
    as.Function0()
) |>
  as.Generic() |>
  as.Monoid()

if (
  mconcat(
    int_sum,
    c(
      1L |> as.Integer(),
      2L |> as.Integer(),
      3L |> as.Integer(),
      4L |> as.Integer()
    ) |>
      identity()
  ) ==
    10L |> as.Integer()
) {
  {
    print("sum folded" |> as.Character())
  }
}
if (
  mconcat(
    int_prod,
    c(
      1L |> as.Integer(),
      2L |> as.Integer(),
      3L |> as.Integer(),
      4L |> as.Integer()
    ) |>
      identity()
  ) ==
    24L |> as.Integer()
) {
  {
    print("product folded" |> as.Character())
  }
}
if (
  mconcat(int_prod, typed_vec(dim = c(0)) |> as.Generic()) == 1L |> as.Integer()
) {
  {
    print("empty folded" |> as.Character())
  }
}
