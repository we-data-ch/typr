#' @include std.R
#' @include generic_functions.R
#' @include types.R

`v` <- structure(
  list('Some', value = 1L |> as.Integer()),
  class = c('Some', 'Union1', 'Union0', 'Option', 'Tag', 'list')
)

`o` <- validate_Option(v)

print("done" |> as.Character())
