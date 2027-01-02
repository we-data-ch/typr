#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method %+% integer
`%+%.integer` <- (function(aa, bb) {
  {
    aa * 10L |> typr_as_Integer() + bb
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function0()

`bx` <- list(val = 9L |> typr_as_Integer()) |> typr_as_Record0()

print(`+`(
  `%%`(7L |> typr_as_Integer(), 2L |> typr_as_Integer()),
  2000L |> typr_as_Integer()
))
print(`+`(
  3000L |> typr_as_Integer(),
  `*`(
    2L |> typr_as_Integer(),
    `%%`(7L |> typr_as_Integer(), 4L |> typr_as_Integer())
  )
))
print(`*`(
  `%/%`(7L |> typr_as_Integer(), 2L |> typr_as_Integer()),
  1000L |> typr_as_Integer()
))
print(`+`(
  `%%`(
    `+`(1L |> typr_as_Integer(), 2L |> typr_as_Integer()),
    2L |> typr_as_Integer()
  ),
  4000L |> typr_as_Integer()
))
print(`+`(
  5000L |> typr_as_Integer(),
  `%+%`(
    `%+%`(1L |> typr_as_Integer(), 2L |> typr_as_Integer()),
    3L |> typr_as_Integer()
  )
))
print(`+`(6000L |> typr_as_Integer(), `%%`(bx$val, 5L |> typr_as_Integer())))
print(`&&`(
  7L |> typr_as_Integer() %% 2L |> typr_as_Integer() == 1L |> typr_as_Integer(),
  TRUE |> typr_as_Boolean()
))
