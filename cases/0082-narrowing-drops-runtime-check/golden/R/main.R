#' @include std.R
#' @include generic_functions.R
#' @include types.R

# Condition narrowing: inside the branch the condition proves the refinement.
#' @method dist numeric
`dist.numeric` <- (function(p) {
  {
    0 |> typr_as_Number()
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

#' @method pos integer
`pos.integer` <- (function(x) {
  {
    x
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method f numeric
`f.numeric` <- (function(v, n) {
  {
    if (length(v) == 2L |> typr_as_Integer()) {
      dist(v)
    } else {
      0 |> typr_as_Number()
    }
    if (2L |> typr_as_Integer() == length(v)) {
      dist(v)
    } else {
      0 |> typr_as_Number()
    }
    if (
      {
        length(v) > 1L |> typr_as_Integer()
      } &&
        {
          length(v) < 3L |> typr_as_Integer()
        }
    ) {
      dist(v)
    } else {
      0 |> typr_as_Number()
    }
    if (n > 0L |> typr_as_Integer()) {
      pos(n)
    } else {
      0L |> typr_as_Integer()
    }
    if (n <= 0L |> typr_as_Integer()) {
      0L |> typr_as_Integer()
    } else {
      pos(n)
    }
    if (
      !{
        n < 1L |> typr_as_Integer()
      }
    ) {
      pos(n)
    } else {
      0L |> typr_as_Integer()
    }
    if (length(v) == 2L |> typr_as_Integer()) {
      if (n > 0L |> typr_as_Integer()) {
        dist(v)
      } else {
        0 |> typr_as_Number()
      }
    } else {
      0 |> typr_as_Number()
    }
    0 |> typr_as_Number()
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()
