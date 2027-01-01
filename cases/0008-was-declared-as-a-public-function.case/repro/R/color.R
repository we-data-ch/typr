#' @include std.R
#' @include generic_functions.R
#' @include types.R
color <- new.env(parent = emptyenv())
local({
Color <- function(x) {
  validate_Color(x)
}
validate_Color <- function(x) {
  if (!is.character(x)) stop("Validation failed for type Color: expected char")
  x
}
color$Color <- Color
})