#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pt <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Pt(x)
}
typr_as_Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "list")
  }
  x <- validate_Pt(x)
  x <- validate(x)
  x
}
as.Pt <- typr_as_Pt
validate_Pt <- function(x) {
  required_fields <- c("x")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pt", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Pt",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Pt: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Pt",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Pt: field 'x' must not contain NA"
    )
  }
  x
}

f <- function(x, ...) UseMethod("f")
M <- new.env(parent = emptyenv())
local({
  `my.v` <- 2L |> typr_as_Integer()

  #' @method as pt
  `as.pt` <- (function(p) {
    {
      p[['x']]
    } |>
      typr_as_Integer()
  }) |>
    typr_as_Generic()

  `_u` <- 7L |> typr_as_Integer()

  #' @method f Pt
  `f.Pt` <- (function(p) {
    {
      p[['x']] + 1L |> typr_as_Integer()
    } |>
      typr_as_Integer()
  }) |>
    typr_as_Generic()

  M$my.v <- my.v
  M$as.pt <- as.pt
  M$`_u` <- `_u`
  M$f.Pt <- f.Pt
  registerS3method("f", "Pt", f.Pt)
})
M$f <- f
f.Pt <- M$f.Pt
print(M$my.v)
print(M$as.pt(Pt(x = 5L |> typr_as_Integer())))
print(M$`_u`)
print(M$f(Pt(x = 1L |> typr_as_Integer())))
