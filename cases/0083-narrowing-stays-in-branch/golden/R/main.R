#' @include std.R
#' @include generic_functions.R
#' @include types.R

# Narrowing must not leak: the else-branch, code after the `if`, and `||` (then) prove nothing.
#' @method dist numeric
`dist.numeric` <- (function(p) {
  {
    0 |> typr_as_Number()
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

#' @method f numeric
`f.numeric` <- (function(v) {
  {
    if (length(v) == 2L |> typr_as_Integer()) {
      1 |> typr_as_Number()
    } else {
      dist(typr_refine_length(v, 2L, "TypR/main.ty:4"))
    }
    dist(typr_refine_length(v, 2L, "TypR/main.ty:5"))
    if (
      {
        length(v) == 2L |> typr_as_Integer()
      } ||
        {
          length(v) == 3L |> typr_as_Integer()
        }
    ) {
      dist(typr_refine_length(v, 2L, "TypR/main.ty:6"))
    } else {
      0 |> typr_as_Number()
    }
    0 |> typr_as_Number()
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()
