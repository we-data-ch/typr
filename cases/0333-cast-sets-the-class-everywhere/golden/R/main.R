#' @include std.R
#' @include generic_functions.R
#' @include types.R

Sale <- function(price, qty, .spread = NULL) {
  explicit <- list()
  if (!missing(price)) {
    explicit[["price"]] <- price
  }
  if (!missing(qty)) {
    explicit[["qty"]] <- qty
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Sale(x)
}
typr_as_Sale <- function(x) {
  if (!inherits(x, "Sale")) {
    class(x) <- c("Sale", "list")
  }
  x <- validate_Sale(x)
  x <- validate(x)
  x
}
as.Sale <- typr_as_Sale
validate_Sale <- function(x) {
  required_fields <- c("price", "qty")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Sale: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Sale", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["price"]])) {
    typr_fail(
      "Sale",
      "price",
      "wrong_class",
      "numeric",
      class(x[["price"]])[1],
      "Validation failed for type Sale: field 'price' must be of class numeric"
    )
  }
  if (anyNA(x[["price"]])) {
    typr_fail(
      "Sale",
      "price",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Sale: field 'price' must not contain NA"
    )
  }
  if (!is.numeric(x[["qty"]])) {
    typr_fail(
      "Sale",
      "qty",
      "wrong_class",
      "numeric",
      class(x[["qty"]])[1],
      "Validation failed for type Sale: field 'qty' must be of class numeric"
    )
  }
  if (anyNA(x[["qty"]])) {
    typr_fail(
      "Sale",
      "qty",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Sale: field 'qty' must not contain NA"
    )
  }
  x
}

#' @method revenue Sale
`revenue.Sale` <- (function(sale) {
  {
    sale$price * sale$qty
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

`raw` <- {
  list(price = 1002, qty = 3)
} |>
  identity()

`sale` <- validate_Sale(raw) |> typr_as_Sale()

print(revenue(sale))
`read_sale` <- (function(rw) {
  validate_Sale(rw) |> typr_as_Sale()
}) |>
  typr_as_Generic()

print(`+`(revenue(read_sale(raw)), 1 |> typr_as_Number()))
print(`+`(revenue(validate_Sale(raw) |> typr_as_Sale()), 2 |> typr_as_Number()))
