#' @include std.R
#' @include generic_functions.R
#' @include types.R

Sales <- function(price, units, .spread = NULL) {
  explicit <- list()
  if (!missing(price)) {
    explicit[["price"]] <- price
  }
  if (!missing(units)) {
    explicit[["units"]] <- units
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Sales(do.call(data.frame, c(x, list(stringsAsFactors = FALSE))))
}
typr_as_Sales <- function(x) {
  if (!inherits(x, "Sales")) {
    class(x) <- c("Sales", "data.frame", "list")
  }
  x <- validate_Sales(x)
  x <- validate(x)
  x
}
as.Sales <- typr_as_Sales
validate_Sales <- function(x) {
  if (!is.data.frame(x)) {
    typr_fail(
      "Sales",
      "",
      "wrong_class",
      "data.frame",
      class(x)[1],
      "Validation failed for type Sales: expected a data.frame"
    )
  }
  required_fields <- c("price", "units")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Sales: missing columns: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Sales", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["price"]])) {
    typr_fail(
      "Sales",
      "price",
      "wrong_class",
      "numeric",
      class(x[["price"]])[1],
      "Validation failed for type Sales: column 'price' must be of class numeric"
    )
  }
  if (anyNA(x[["price"]])) {
    typr_fail(
      "Sales",
      "price",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Sales: column 'price' must not contain NA"
    )
  }
  if (!is.numeric(x[["units"]])) {
    typr_fail(
      "Sales",
      "units",
      "wrong_class",
      "numeric",
      class(x[["units"]])[1],
      "Validation failed for type Sales: column 'units' must be of class numeric"
    )
  }
  if (anyNA(x[["units"]])) {
    typr_fail(
      "Sales",
      "units",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Sales: column 'units' must not contain NA"
    )
  }
  if (nrow(x) != 3) {
    stop(paste0(
      "Validation failed for type Sales: expected 3 rows, got ",
      nrow(x)
    ))
  }
  x
}
#' @method with_vat Sales
`with_vat.Sales` <- (function(s) {
  {
    1 |> typr_as_Number()
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

`raw` <- data.frame(
  units = c(
    1 |> typr_as_Number(),
    2 |> typr_as_Number(),
    3 |> typr_as_Number()
  ),
  price = c(5 |> typr_as_Number(), 6 |> typr_as_Number(), 7 |> typr_as_Number())
) |>
  typr_as_Sales()

`s` <- validate_Sales(raw) |> typr_as_Sales()

with_vat(s)
