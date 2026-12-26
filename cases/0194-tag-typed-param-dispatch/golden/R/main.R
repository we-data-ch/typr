#' @include std.R
#' @include generic_functions.R
#' @include types.R

# A function whose parameter is annotated with a tag type type-checks,
# but the generated S3 method is named after a synthetic class (`Tag0`)
# that the tag value never carries, so the call fails at runtime.
#' @method nom_de Personne
`nom_de.Personne` <- (function(p) {
  {
    {
      match_val__ <- p
      if (match_val__[[1]] == 'Personne') {
        n <- match_val__[["value"]]
        n
      }
    }
  } |>
    as.Character()
}) |>
  as.Generic()

print(nom_de(structure(
  list('Personne', value = "Pierre" |> as.Character()),
  class = c('Personne', 'Tag', 'list')
)))
print("reached end" |> as.Character())
