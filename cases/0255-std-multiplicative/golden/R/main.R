#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pt <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  as.Pt(x)
}
as.Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "Multiplicative", "list")
  }
  x <- validate_Pt(x)
  x <- typr_validate(x)
  x
}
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

#' @method * Pt
`*.Pt` <- (function(a, b) {
  Pt(x = a[["x", exact = TRUE]] * b[["x", exact = TRUE]])
}) |>
  as.Generic()

#' @method square Multiplicative
`square.Multiplicative` <- (function(a) {
  {
    a * a
  } |>
    as.Multiplicative()
}) |>
  as.Generic()
#' @method square default
`square.default` <- `square.Multiplicative`

if (square(3L |> as.Integer()) == 9L |> as.Integer()) {
  {
    print("int multiplicative" |> as.Character())
  }
}
if (square(1.5 |> as.Number()) == 2.25 |> as.Number()) {
  {
    print("num multiplicative" |> as.Character())
  }
}
if (
  square(Pt(x = 3L |> as.Integer()))[["x", exact = TRUE]] == 9L |> as.Integer()
) {
  {
    print("record multiplicative" |> as.Character())
  }
}
