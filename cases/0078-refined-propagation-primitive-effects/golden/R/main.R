#' @include std.R
#' @include generic_functions.R
#' @include types.R

# rev/head/tail: declared length effects. `head(a, 9)` clamps to 5; a call to an
# unrelated function gets no refinement, so its result is checked at the boundary.

`a` <- c(
  1L |> typr_as_Integer(),
  2L |> typr_as_Integer(),
  3L |> typr_as_Integer(),
  4L |> typr_as_Integer(),
  5L |> typr_as_Integer()
) |>
  identity() |>
  identity()

`r` <- rev(a) |> identity()

`h` <- head(a, 2L |> typr_as_Integer()) |> identity()

`t` <- tail(a, 3L |> typr_as_Integer()) |> identity()

`d` <- head(a, -2L |> typr_as_Integer()) |> identity()

`all` <- head(a, 9L |> typr_as_Integer()) |> identity()

`n` <- length(rev(a)) |> typr_as_Integer()

#' @method idf integer
`idf.integer` <- (function(x) {
  {
    x
  } |>
    identity()
}) |>
  typr_as_Generic()

`k` <- typr_refine_length(idf(a), 5L, "TypR/main.ty:13") |> identity()
