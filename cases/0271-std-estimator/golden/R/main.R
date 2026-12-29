#' @include std.R
#' @include generic_functions.R
#' @include types.R

Line <- function(slope, .spread = NULL) {
  explicit <- list()
  if (!missing(slope)) {
    explicit[["slope"]] <- slope
  }
  x <- typr_spread_record(explicit, .spread)
  as.Line(x)
}
as.Line <- function(x) {
  if (!inherits(x, "Line")) {
    class(x) <- c("Line", "Estimator", "Interface0", "Predictor", "list")
  }
  x <- validate_Line(x)
  x <- typr_validate(x)
  x
}
validate_Line <- function(x) {
  required_fields <- c("slope")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Line: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Line", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["slope"]])) {
    typr_fail(
      "Line",
      "slope",
      "wrong_class",
      "numeric",
      class(x[["slope"]])[1],
      "Validation failed for type Line: field 'slope' must be of class numeric"
    )
  }
  if (anyNA(x[["slope"]])) {
    typr_fail(
      "Line",
      "slope",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Line: field 'slope' must not contain NA"
    )
  }
  x
}

#' @method fit Line
`fit.Line` <- (function(m, x, y) {
  Line(slope = y / x)
}) |>
  as.Generic()

#' @method predict Line
`predict.Line` <- (function(m, x) {
  {
    m[["slope", exact = TRUE]] * x
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method train default
`train.default` <- (function(e, x, y) {
  {
    fit(e, x, y)
  } |>
    as.Estimator()
}) |>
  as.Generic()

#' @method ask Interface0
`ask.Interface0` <- (function(m, x) {
  {
    predict(m, x)
  } |>
    as.Number()
}) |>
  as.Generic()
#' @method ask default
`ask.default` <- `ask.Interface0`

if (
  ask(
    train(Line(slope = 0 |> as.Number()), 2 |> as.Number(), 6 |> as.Number()),
    5 |> as.Number()
  ) ==
    15 |> as.Number()
) {
  {
    print("estimated" |> as.Character())
  }
}
