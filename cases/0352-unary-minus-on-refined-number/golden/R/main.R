#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method flip numeric
`flip.numeric` <- (function(d) {
  {
    if (d >= 0 |> typr_as_Number()) {
      -d
    } else {
      d
    }
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

print(flip(3 |> typr_as_Number()))
