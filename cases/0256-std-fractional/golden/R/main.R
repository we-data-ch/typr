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
    class(x) <- c("Pt", "Fractional", "list")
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

#' @method / Pt
`/.Pt` <- (function(a, b) {
  Pt(x = a[["x", exact = TRUE]])
}) |>
  as.Generic()

#' @method ratio Fractional
`ratio.Fractional` <- (function(a, b) {
  {
    a / b
  } |>
    as.Fractional()
}) |>
  as.Generic()
#' @method ratio default
`ratio.default` <- `ratio.Fractional`

if (ratio(1 |> as.Number(), 4 |> as.Number()) == 0.25 |> as.Number()) {
  {
    print("num fractional" |> as.Character())
  }
}
if (
  ratio(Pt(x = 3L |> as.Integer()), Pt(x = 5L |> as.Integer()))[[
    "x",
    exact = TRUE
  ]] ==
    3L |> as.Integer()
) {
  {
    print("record fractional" |> as.Character())
  }
}
