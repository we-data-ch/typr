#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method half integer
`half.integer` <- (function(x) {
  {
    if (x > 1L |> as.Integer()) {
      structure(
        list('Some', value = x - 1L |> as.Integer()),
        class = c('Some', 'Union0', 'Tag', 'list')
      )
    } else {
      structure(list('None'), class = c('None', 'Union0', 'Tag', 'list'))
    }
  } |>
    as.Option()
}) |>
  as.Generic()

#' @method show Union0
`show.Union0` <- (function(o) {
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

print(show(half(8L |> as.Integer())))
