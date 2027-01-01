#' @include std.R
#' @include generic_functions.R
#' @include types.R

Coords <- function(x) {
  typr_as_Coords(x)
}
typr_as_Coords <- function(x) {
  if (!inherits(x, "Coords")) {
    class(x) <- c("Coords", "Array17", "Array0", class(x))
  }
  x <- validate_Coords(x)
  x <- validate(x)
  x
}
as.Coords <- typr_as_Coords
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
    c + c(1L |> typr_as_Integer(), 0L |> typr_as_Integer()) |> identity()
  } |>
    typr_as_Coords()
}) |>
  typr_as_Generic()

`cs` <- struct(
  list(
    c(0L |> typr_as_Integer(), 0L |> typr_as_Integer()) |> identity(),
    c(1L |> typr_as_Integer(), 1L |> typr_as_Integer()) |> identity()
  ),
  'Tuple'
) |>
  typr_as_Tuple0()

`r` <- base::lapply(erase(to_native(cs)), function(x) {
  erase(move(typr_as_Coords(x)))
})

print(length(r))
