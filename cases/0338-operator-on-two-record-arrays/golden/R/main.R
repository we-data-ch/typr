#' @include std.R
#' @include generic_functions.R
#' @include types.R

Interval <- function(hi, lo, .spread = NULL) {
  explicit <- list()
  if (!missing(hi)) {
    explicit[["hi"]] <- hi
  }
  if (!missing(lo)) {
    explicit[["lo"]] <- lo
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Interval(x)
}
typr_as_Interval <- function(x) {
  if (!inherits(x, "Interval")) {
    class(x) <- c("Interval", "list")
  }
  x <- validate_Interval(x)
  x <- validate(x)
  x
}
as.Interval <- typr_as_Interval
validate_Interval <- function(x) {
  required_fields <- c("hi", "lo")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Interval: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Interval", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["hi"]])) {
    typr_fail(
      "Interval",
      "hi",
      "wrong_class",
      "numeric",
      class(x[["hi"]])[1],
      "Validation failed for type Interval: field 'hi' must be of class numeric"
    )
  }
  if (anyNA(x[["hi"]])) {
    typr_fail(
      "Interval",
      "hi",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Interval: field 'hi' must not contain NA"
    )
  }
  if (!is.numeric(x[["lo"]])) {
    typr_fail(
      "Interval",
      "lo",
      "wrong_class",
      "numeric",
      class(x[["lo"]])[1],
      "Validation failed for type Interval: field 'lo' must be of class numeric"
    )
  }
  if (anyNA(x[["lo"]])) {
    typr_fail(
      "Interval",
      "lo",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Interval: field 'lo' must not contain NA"
    )
  }
  x
}

#' @method + Interval
`+.Interval` <- (function(left, right) {
  Interval(lo = left$lo + right$lo, hi = left$hi + right$hi)
}) |>
  typr_as_Generic()

`ivs` <- typed_vec(
  Interval(lo = 0 |> typr_as_Number(), hi = 1 |> typr_as_Number()),
  Interval(lo = 1 |> typr_as_Number(), hi = 2 |> typr_as_Number()),
  dim = c(2)
) |>
  typr_as_Array0()

`sums` <- vec_apply(`+`, ivs, ivs)

print(`+`(length(sums), 70L |> typr_as_Integer()))
print(`+`(sums[[2L |> typr_as_Integer()]]$hi, 90 |> typr_as_Number()))
