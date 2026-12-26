#' @include std.R
#' @include generic_functions.R
#' @include types.R

# `use a::b` must import `b`, not look up one name called `a::b`.
Geo <- new.env(parent = emptyenv())
local({
  #' @export
  `circle_ratio` <- 3.25 |> as.Number()

  #' @export
  `sides` <- 4L |> as.Integer()

  Geo$circle_ratio <- circle_ratio
  Geo$sides <- sides
})
circle_ratio <- Geo$circle_ratio
corners <- Geo$sides
print(circle_ratio)
print(corners)
