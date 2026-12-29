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
    class(x) <- c("Pt", "Semigroup", "list")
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

#' @method combine Pt
`combine.Pt` <- (function(a, b) {
  Pt(x = a[["x", exact = TRUE]] + b[["x", exact = TRUE]])
}) |>
  as.Generic()

#' @method twice Semigroup
`twice.Semigroup` <- (function(a) {
  {
    combine(a, a)
  } |>
    as.Semigroup()
}) |>
  as.Generic()
#' @method twice default
`twice.default` <- `twice.Semigroup`

if (
  twice(Pt(x = 3L |> as.Integer()))[["x", exact = TRUE]] == 6L |> as.Integer()
) {
  {
    print("record combined" |> as.Character())
  }
}
