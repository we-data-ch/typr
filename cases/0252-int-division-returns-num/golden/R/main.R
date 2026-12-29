#' @include std.R
#' @include generic_functions.R
#' @include types.R

`a` <- 1L |> as.Integer()

`b` <- 2L |> as.Integer()

`r` <- `/`(a, b) |> as.Number()

if (r == 0.5 |> as.Number()) {
  {
    print("int division ok" |> as.Character())
  }
}
