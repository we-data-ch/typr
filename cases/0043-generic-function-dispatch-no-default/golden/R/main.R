#' @include std.R
#' @include generic_functions.R
#' @include types.R

# Found while attempting Phase D.3 of soundness_plan.md (column j: generic
# instantiation, `id(foreign_val)`). NOT Foreign<T>-specific: reproduces for
# a plain int argument, no @extern/Foreign<T> involved at all.
#' @method id default
`id.default` <- (function(x) {
  {
    x
  } |>
    as.Generic()
}) |>
  as.Generic()

`m` <- 5L |> as.Integer()

print(id(m))
