#' @include std.R
#' @include generic_functions.R
#' @include types.R

Mean <- function(n, total, .spread = NULL) {
  explicit <- list()
  if (!missing(n)) {
    explicit[["n"]] <- n
  }
  if (!missing(total)) {
    explicit[["total"]] <- total
  }
  x <- typr_spread_record(explicit, .spread)
  as.Mean(x)
}
as.Mean <- function(x) {
  if (!inherits(x, "Mean")) {
    class(x) <- c("Mean", "OnlineStatistic", "list")
  }
  x <- validate_Mean(x)
  x <- typr_validate(x)
  x
}
validate_Mean <- function(x) {
  required_fields <- c("n", "total")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Mean: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Mean", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["n"]])) {
    typr_fail(
      "Mean",
      "n",
      "wrong_class",
      "numeric",
      class(x[["n"]])[1],
      "Validation failed for type Mean: field 'n' must be of class numeric"
    )
  }
  if (anyNA(x[["n"]])) {
    typr_fail(
      "Mean",
      "n",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Mean: field 'n' must not contain NA"
    )
  }
  if (!is.numeric(x[["total"]])) {
    typr_fail(
      "Mean",
      "total",
      "wrong_class",
      "numeric",
      class(x[["total"]])[1],
      "Validation failed for type Mean: field 'total' must be of class numeric"
    )
  }
  if (anyNA(x[["total"]])) {
    typr_fail(
      "Mean",
      "total",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Mean: field 'total' must not contain NA"
    )
  }
  x
}

#' @method update_with Mean
`update_with.Mean` <- (function(s, x) {
  Mean(
    n = s[["n", exact = TRUE]] + 1 |> as.Number(),
    total = s[["total", exact = TRUE]] + x
  )
}) |>
  as.Generic()

#' @method merge_with Mean
`merge_with.Mean` <- (function(a, b) {
  Mean(
    n = a[["n", exact = TRUE]] + b[["n", exact = TRUE]],
    total = a[["total", exact = TRUE]] + b[["total", exact = TRUE]]
  )
}) |>
  as.Generic()

#' @method finalize Mean
`finalize.Mean` <- (function(s) {
  {
    s[["total", exact = TRUE]] / s[["n", exact = TRUE]]
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method observe default
`observe.default` <- (function(s, x, y) {
  {
    finalize(merge_with(update_with(s, x), update_with(s, y)))
  } |>
    as.Number()
}) |>
  as.Generic()

if (
  observe(
    Mean(n = 0 |> as.Number(), total = 0 |> as.Number()),
    2 |> as.Number(),
    4 |> as.Number()
  ) ==
    3 |> as.Number()
) {
  {
    print("mean computed" |> as.Character())
  }
}
