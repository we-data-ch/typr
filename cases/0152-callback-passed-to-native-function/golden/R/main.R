#' @include std.R
#' @include generic_functions.R
#' @include types.R

Coords <- function(x) {
  as.Coords(x)
}
as.Coords <- function(x) {
  if (!inherits(x, "Coords")) {
    class(x) <- c("Coords", "Array17", "Array0", class(x))
  }
  x <- validate_Coords(x)
  x <- typr_validate(x)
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

#' @method move Coords
`move.Coords` <- (function(c) {
  {
    c + c(1L |> as.Integer(), 0L |> as.Integer()) |> identity()
  } |>
    as.Coords()
}) |>
  as.Generic()

`cs` <- struct(
  list(
    c(0L |> as.Integer(), 0L |> as.Integer()) |> identity(),
    c(1L |> as.Integer(), 1L |> as.Integer()) |> identity()
  ),
  'Tuple'
) |>
  as.Tuple0()

`r` <- base::lapply(erase(to_native(cs)), function(x) erase(move(as.Coords(x))))

print(length(r))
