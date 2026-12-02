#' @include std.R
#' @include generic_functions.R
#' @include types.R

Coords <- function(x) {
  as.Coords(x)
}
as.Coords <- function(x) {
  if (!inherits(x, "Coords")) {
    class(x) <- c("Coords", "Array16", "Array0", class(x))
  }
  x <- validate_Coords(x)
  x <- validate(x)
  x
}
validate_Coords <- function(x) {
  if (!(is.integer(x) || (is.numeric(x) && all(x == trunc(x))))) {
    stop("Validation failed for type Coords: expected an integer vector")
  }
  if (length(x) != 2) {
    stop(paste0(
      "Validation failed for type Coords: expected length 2, got ",
      length(x)
    ))
  }
  x
}

`a` <- c(1L |> as.Integer(), 1L |> as.Integer()) |> identity() |> as.Coords()

#' @method same default
`same.default` <- (function(x, y) {
  {
    from_bool(base::identical(erase(to_native(x)), erase(to_native(y))))
  } |>
    as.Boolean()
}) |>
  as.Generic()

print(same(a, c(1L |> as.Integer(), 1L |> as.Integer()) |> identity()))
