#' @include std.R
#' @include generic_functions.R
#' @include types.R

print(system2(
  "echo" |> as.Character(),
  "hi" |> as.Character(),
  TRUE |> as.Boolean()
))
