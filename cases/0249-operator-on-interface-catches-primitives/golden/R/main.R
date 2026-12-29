#' @include std.R
#' @include generic_functions.R
#' @include types.R

Money <- function(c, .spread = NULL) {
  explicit <- list()
  if (!missing(c)) {
    explicit[["c"]] <- c
  }
  x <- typr_spread_record(explicit, .spread)
  as.Money(x)
}
as.Money <- function(x) {
  if (!inherits(x, "Money")) {
    class(x) <- c("Money", "Priced", "list")
  }
  x <- validate_Money(x)
  x <- typr_validate(x)
  x
}
validate_Money <- function(x) {
  required_fields <- c("c")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Money: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Money", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["c"]], "integer")) {
    typr_fail(
      "Money",
      "c",
      "wrong_class",
      "integer",
      class(x[["c"]])[1],
      "Validation failed for type Money: field 'c' must be of class integer"
    )
  }
  if (anyNA(x[["c"]])) {
    typr_fail(
      "Money",
      "c",
      "na",
      "integer",
      "NA",
      "Validation failed for type Money: field 'c' must not contain NA"
    )
  }
  x
}

#' @method price Money
`price.Money` <- (function(m) {
  {
    m[["c", exact = TRUE]]
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method + Priced
`+.Priced` <- (function(a, b) {
  {
    price(a) + price(b)
  } |>
    as.Integer()
}) |>
  as.Generic()

`m` <- Money(c = 4L |> as.Integer())

if (m + m == 8L |> as.Integer()) {
  {
    print("interface operator ok" |> as.Character())
  }
}
