#' @include std.R
#' @include generic_functions.R
#' @include types.R

`vals` <- c(
  10L |> typr_as_Integer(),
  20L |> typr_as_Integer(),
  30L |> typr_as_Integer()
) |>
  identity()

vals <- set_at(vals, 1L |> typr_as_Integer(), 51L |> typr_as_Integer())
vals <- set_at(
  vals,
  length(vals) + 1L |> typr_as_Integer() - 1L |> typr_as_Integer(),
  73L |> typr_as_Integer()
)
print(vals)
`rec` <- list(
  xs = c(
    1L |> typr_as_Integer(),
    2L |> typr_as_Integer(),
    3L |> typr_as_Integer()
  ) |>
    identity()
) |>
  typr_as_Record0()

rec$xs <- set_at(rec$xs, 2L |> typr_as_Integer(), 92L |> typr_as_Integer())
print(rec$xs)
`recs` <- typed_vec(
  list(age = 3L |> typr_as_Integer()) |> typr_as_Generic(),
  list(age = 4L |> typr_as_Integer()) |> typr_as_Generic(),
  dim = c(2)
) |>
  typr_as_Array1()

recs <- set_at(
  recs,
  1L |> typr_as_Integer(),
  list(age = 77L |> typr_as_Integer()) |> typr_as_Generic()
)
print(recs[[1L |> typr_as_Integer()]]$age)
`edit` <- (function(env, val) {
  {
    env[["k" |> typr_as_Character()]] <- val
    env[["k" |> typr_as_Character()]]
  } |>
    identity()
}) |>
  typr_as_Function94()

print(edit(
  list(k = 1L |> typr_as_Integer()) |> typr_as_Generic(),
  88L |> typr_as_Integer()
))
