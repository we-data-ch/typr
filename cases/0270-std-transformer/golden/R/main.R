#' @include std.R
#' @include generic_functions.R
#' @include types.R

Shift <- function(by, .spread = NULL) {
  explicit <- list()
  if (!missing(by)) {
    explicit[["by"]] <- by
  }
  x <- typr_spread_record(explicit, .spread)
  as.Shift(x)
}
as.Shift <- function(x) {
  if (!inherits(x, "Shift")) {
    class(x) <- c("Shift", "Transformer", "list")
  }
  x <- validate_Shift(x)
  x <- typr_validate(x)
  x
}
validate_Shift <- function(x) {
  required_fields <- c("by")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Shift: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Shift", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["by"]])) {
    typr_fail(
      "Shift",
      "by",
      "wrong_class",
      "numeric",
      class(x[["by"]])[1],
      "Validation failed for type Shift: field 'by' must be of class numeric"
    )
  }
  if (anyNA(x[["by"]])) {
    typr_fail(
      "Shift",
      "by",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Shift: field 'by' must not contain NA"
    )
  }
  x
}

#' @method fit Shift
`fit.Shift` <- (function(t, x) {
  Shift(by = x)
}) |>
  as.Generic()

#' @method transform Shift
`transform.Shift` <- (function(t, x) {
  {
    x - t[["by", exact = TRUE]]
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method fit_then default
`fit_then.default` <- (function(t, x, y) {
  {
    transform(fit(t, x), y)
  } |>
    as.Number()
}) |>
  as.Generic()

if (
  fit_then(Shift(by = 0 |> as.Number()), 2 |> as.Number(), 7 |> as.Number()) ==
    5 |> as.Number()
) {
  {
    print("transformed" |> as.Character())
  }
}
