#' @include std.R
#' @include generic_functions.R
#' @include types.R

`rec` <- list(
  xs = c(
    11L |> typr_as_Integer(),
    12L |> typr_as_Integer(),
    13L |> typr_as_Integer()
  ) |>
    identity(),
  age = 3L |> typr_as_Integer()
) |>
  typr_as_Record0()

`getv` <- (function() {
  {
    c(
      21L |> typr_as_Integer(),
      22L |> typr_as_Integer(),
      23L |> typr_as_Integer()
    ) |>
      identity()
  } |>
    erase()
}) |>
  typr_as_Function0()

print(rec$xs[[2L |> typr_as_Integer()]])
print((getv())[[1L |> typr_as_Integer()]])
print((function(x) x[[length(x)]])((getv())))
print((c(
  31L |> typr_as_Integer(),
  32L |> typr_as_Integer(),
  33L |> typr_as_Integer()
) |>
  identity())[[2L |> typr_as_Integer()]])
print(-((getv())[[2L |> typr_as_Integer()]]))
print(`+`(rec$age, 40L |> typr_as_Integer()))
`getter` <- function(a) {
  a[[1L |> typr_as_Integer()]]
}

`item` <- getter(
  c(5101L |> typr_as_Integer(), 52L |> typr_as_Integer()) |> identity()
) |>
  typr_as_Integer()

print(item)
