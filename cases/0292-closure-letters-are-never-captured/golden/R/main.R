#' @include std.R
#' @include generic_functions.R
#' @include types.R

`a` <- 100L |> as.Integer()

`limit` <- 10L |> as.Integer()

`add` <- function(a, b) {
  a + b
}

`below` <- function(a) {
  a < limit
}

print(paste(
  "add" |> as.Character(),
  add(1L |> as.Integer(), 2L |> as.Integer())
))
print(paste("below" |> as.Character(), below(3L |> as.Integer())))
#' @method get Union0
`get.Union0` <- (function(opt) {
  {
    {
      match_val__ <- opt
      if (match_val__[[1]] == 'Some') {
        x <- match_val__[["body"]]
        {
          x + 1L |> as.Integer()
        }
      } else if (match_val__[[1]] == 'None') {
        {
          0L |> as.Integer()
        }
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste(
  "get" |> as.Character(),
  get(structure(
    list('Some', body = 4L |> as.Integer()),
    class = c('Some', 'Union0', 'Tag', 'list')
  ))
))
