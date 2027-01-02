#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method f default
`f.default` <- (function(x) {
  {
    base::get0(
      erase(to_native("a" |> typr_as_Character())),
      envir = erase(to_native(x)),
      inherits = erase(to_native(FALSE |> typr_as_Boolean()))
    )
  } |>
    identity()
}) |>
  typr_as_Generic()
