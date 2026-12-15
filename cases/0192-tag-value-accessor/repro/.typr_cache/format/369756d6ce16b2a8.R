#' @include std.R
#' @include generic_functions.R
#' @include types.R

# RFC-0000 (rfcs/0000-tag-value-accessor.md): `$value` / `.value` reads a tag's payload.
`pierre` <- structure(
  list('Personne', value = "Pierre" |> as.Character()),
  class = c('Personne', 'Tag', 'list')
)

`nom` <- pierre[["value"]] |> as.Character()

print(nom)
print(pierre[['value']])
`p` <- structure(
  list(
    'Point',
    value = list(x = 1L |> as.Integer(), y = 2L |> as.Integer()) |> as.Generic()
  ),
  class = c('Point', 'Tag', 'list')
)

`x` <- p[["value"]]$x |> as.Integer()

print(x)
`t` <- structure(
  list('Celsius', value = 21.5 |> as.Number()),
  class = c('Celsius', 'Union0', 'Tag', 'list')
) |>
  as.Union0()

`degres` <- t[["value"]] |> as.Number()

print(degres)
`u` <- structure(
  list('Nom', value = "cle-7" |> as.Character()),
  class = c('Nom', 'Union1', 'Tag', 'list')
) |>
  as.Union1()

`cle` <- u[["value"]] |> as.Union2()

print(cle)
`o` <- structure(
  list('Some', value = 3L |> as.Integer()),
  class = c('Some', 'Union3', 'Tag', 'list')
) |>
  as.Union3()

`via_match` <- {
  match_val__ <- o
  if (match_val__[[1]] == 'Some') {
    n <- match_val__[["value"]]
    n
  } else if (match_val__[[1]] == 'None') {
    0L |> as.Integer()
  }
} |>
  as.Integer()

print(via_match)
print("reached end" |> as.Character())
