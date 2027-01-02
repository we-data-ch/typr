#' @include std.R
#' @include generic_functions.R
#' @include types.R

`describe` <- (function(x) {
  {
    UseMethod("describe")
  }
}) |>
  typr_as_Function33()

`describe.foo` <- (function(x) {
  {
    "a foo" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Function17()

print(describe({
  structure(1, class = "foo")
}))
