#' @include std.R
#' @include generic_functions.R
#' @include types.R

# A user function whose first parameter is a `State<int>` type-checks, but its
# S3 method is named after a synthetic class (`State0`) that no value carries.
#' @method inc State
`inc.State` <- (function(c) {
  {
    set(c, get(c) + 1L |> as.Integer())
    get(c)
  } |>
    as.Integer()
}) |>
  as.Generic()

`s` <- state(41000L |> as.Integer())

print(inc(s))
print("reached end" |> as.Character())
