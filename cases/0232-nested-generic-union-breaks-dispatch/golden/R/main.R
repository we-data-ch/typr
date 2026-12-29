#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method show_it Union0
`show_it.Union0` <- (function(o) {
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

print(show_it(structure(
  list('Some', value = 1L |> as.Integer()),
  class = c('Some', 'Union0', 'Union1', 'Option', 'Tag', 'list')
)))
`o` <- structure(
  list(
    'Some',
    value = structure(
      list('Some', value = 1L |> as.Integer()),
      class = c('Some', 'Union0', 'Union1', 'Option', 'Tag', 'list')
    )
  ),
  class = c('Some', 'Union1', 'Union0', 'Option', 'Tag', 'list')
) |>
  as.Option()
