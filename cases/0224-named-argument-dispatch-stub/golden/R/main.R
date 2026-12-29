#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method glue integer
`glue.integer` <- (function(p, x) {
  {
    paste(p, x, sep = "_" |> as.Character())
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method minus integer
`minus.integer` <- (function(u, v) {
  {
    u - v
  } |>
    as.Integer()
}) |>
  as.Function0()

#' @method opt integer
`opt.integer` <- (function(
  p,
  q = "q" |> as.Character(),
  x = "d" |> as.Character()
) {
  {
    paste(p, q, x)
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method x_last integer
`x_last.integer` <- (function(a) {
  {
    glue(a, "last" |> as.Character())
  } |>
    as.Character()
}) |>
  as.Function3()

#' @method all_named integer
`all_named.integer` <- (function(a) {
  {
    glue(a, "named" |> as.Character())
  } |>
    as.Character()
}) |>
  as.Function3()

#' @method swapped integer
`swapped.integer` <- (function(a) {
  {
    minus(10L |> as.Integer(), a)
  } |>
    as.Integer()
}) |>
  as.Function4()

#' @method skipped integer
`skipped.integer` <- (function(a) {
  {
    opt(a, , "y" |> as.Character())
  } |>
    as.Character()
}) |>
  as.Function3()

print(x_last(1L |> as.Integer()))
print(all_named(1L |> as.Integer()))
print(swapped(1L |> as.Integer()))
print(skipped(1L |> as.Integer()))
print(opt(2L |> as.Integer(), , "z" |> as.Character()))
