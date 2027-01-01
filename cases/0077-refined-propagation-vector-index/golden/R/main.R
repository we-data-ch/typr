#' @include std.R
#' @include generic_functions.R
#' @include types.R

# Index/comparison/length results carry their length: a proven `[3, int]` needs no check.
`a` <- c(
  1L |> typr_as_Integer(),
  2L |> typr_as_Integer(),
  3L |> typr_as_Integer(),
  4L |> typr_as_Integer(),
  5L |> typr_as_Integer()
) |>
  identity() |>
  identity()

`head3` <- a[seq(
  1L |> typr_as_Integer(),
  3L |> typr_as_Integer(),
  1L |> typr_as_Integer()
)] |>
  identity()

`mid` <- a[seq(
  2L |> typr_as_Integer(),
  4L |> typr_as_Integer(),
  1L |> typr_as_Integer()
)] |>
  identity()

`big` <- typr_refine_length(
  a[a > 2L |> typr_as_Integer()],
  3L,
  "TypR/main.ty:5"
) |>
  identity()

`n` <- length(a) |> typr_as_Integer()
