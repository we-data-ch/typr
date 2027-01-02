#' @include std.R
#' @include generic_functions.R
#' @include types.R

Date <- function(day, .spread = NULL) {
  explicit <- list()
  if (!missing(day)) {
    explicit[["day"]] <- day
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Date(x)
}
typr_as_Date <- function(x) {
  if (!inherits(x, "Date")) {
    class(x) <- c("Date", "list")
  }
  x <- validate_Date(x)
  x <- validate(x)
  x
}
validate_Date <- function(x) {
  required_fields <- c("day")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Date: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Date", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["day"]], "integer")) {
    typr_fail(
      "Date",
      "day",
      "wrong_class",
      "integer",
      class(x[["day"]])[1],
      "Validation failed for type Date: field 'day' must be of class integer"
    )
  }
  if (anyNA(x[["day"]])) {
    typr_fail(
      "Date",
      "day",
      "na",
      "integer",
      "NA",
      "Validation failed for type Date: field 'day' must not contain NA"
    )
  }
  x
}


print(base::eval(erase(to_native(base::str2lang(to_native(
  "format(as.Date('2026-01-01'))" |> typr_as_Character()
))))))
