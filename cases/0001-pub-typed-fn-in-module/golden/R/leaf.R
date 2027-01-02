#' @include std.R
#' @include generic_functions.R
#' @include types.R
leaf <- new.env(parent = emptyenv())
local({
`g` <- (function() {
1L |> typr_as_Integer()
} |> typr_as_Integer()) |> typr_as_Function58()

leaf$g <- g
})