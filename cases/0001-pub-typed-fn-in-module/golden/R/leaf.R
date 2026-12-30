#' @include std.R
#' @include generic_functions.R
#' @include types.R
leaf <- new.env(parent = emptyenv())
local({
`g` <- (function() {
1L |> as.Integer()
} |> as.Integer()) |> as.Function57()

leaf$g <- g
})