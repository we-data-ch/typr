#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method put State
`put.State` <- (function(cnt) {
  {
    set(cnt, "x" |> typr_as_Character())
  } |>
    typr_as_Empty0()
}) |>
  typr_as_Generic()

`ids` <- state(
  c(1L |> typr_as_Integer(), 2L |> typr_as_Integer()) |> identity()
) |>
  typr_as_State()

set(
  ids,
  c(
    3L |> typr_as_Integer(),
    4L |> typr_as_Integer(),
    5L |> typr_as_Integer()
  ) |>
    identity()
)
print(`+`(length(get(ids)), 1000L |> typr_as_Integer()))
