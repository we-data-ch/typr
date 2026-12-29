#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method %>>% function
`%>>%.function` <- (function(f, g) {
  {
    (function(x) {
      {
        g(f(x))
      } |>
        as.Generic()
    }) |>
      as.Generic()
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method %>=>% function
`%>=>%.function` <- (function(f, g) {
  {
    (function(x) {
      {
        {
          match_val__ <- f(x)
          if (match_val__[[1]] == 'Some') {
            v <- match_val__[["value"]]
            g(v)
          } else if (match_val__[[1]] == 'None') {
            structure(list('None'), class = c('None', 'Union1', 'Tag', 'list'))
          }
        }
      } |>
        as.Option()
    }) |>
      as.Generic()
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method %<+>% integer
`%<+>%.integer` <- (function(a, b) {
  {
    a - b
  } |>
    as.Integer()
}) |>
  as.Function0()

#' @method inc integer
`inc.integer` <- (function(x) {
  {
    x + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Function10()

#' @method dbl integer
`dbl.integer` <- (function(x) {
  {
    x * 2L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Function10()

#' @method half integer
`half.integer` <- (function(x) {
  {
    if (x > 1L |> as.Integer()) {
      structure(
        list('Some', value = x - 1L |> as.Integer()),
        class = c('Some', 'Union1', 'Tag', 'list')
      )
    } else {
      structure(list('None'), class = c('None', 'Union1', 'Tag', 'list'))
    }
  } |>
    as.Option()
}) |>
  as.Generic()

#' @method show_it Union1
`show_it.Union1` <- (function(o) {
  {
    {
      match_val__ <- o
      if (match_val__[[1]] == 'Some') {
        v <- match_val__[["value"]]
        "some" |> as.Character()
      } else if (match_val__[[1]] == 'None') {
        "none" |> as.Character()
      }
    }
  } |>
    as.Character()
}) |>
  as.Generic()

`h` <- `%>>%`(`%>>%`(inc.integer, dbl.integer), inc.integer)

print(h(3L |> as.Integer()))
`q` <- `%>=>%`(half.integer, half.integer)

print(show_it(q(8L |> as.Integer())))
print(`%<+>%`(
  `+`(1L |> as.Integer(), 2L |> as.Integer()),
  `*`(3L |> as.Integer(), 4L |> as.Integer())
))
print(`%<+>%`(
  `%<+>%`(10L |> as.Integer(), 3L |> as.Integer()),
  2L |> as.Integer()
))
`k` <- `%>>%`(inc.integer, dbl.integer)

print(k(1L |> as.Integer()))
`x` <- 5L |> as.Integer()

print(x > -1L |> as.Integer())
print(`*`(x, -1L |> as.Integer()))
print(x <= -1L |> as.Integer())
