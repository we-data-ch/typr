#' @include std.R
#' @include generic_functions.R
#' @include types.R

Uni <- function(hi, lo, .spread = NULL) {
  explicit <- list()
  if (!missing(hi)) {
    explicit[["hi"]] <- hi
  }
  if (!missing(lo)) {
    explicit[["lo"]] <- lo
  }
  x <- typr_spread_record(explicit, .spread)
  as.Uni(x)
}
as.Uni <- function(x) {
  if (!inherits(x, "Uni")) {
    class(x) <- c("Uni", "ContinuousDistribution", "list")
  }
  x <- validate_Uni(x)
  x <- typr_validate(x)
  x
}
validate_Uni <- function(x) {
  required_fields <- c("hi", "lo")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Uni: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Uni", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["hi"]])) {
    typr_fail(
      "Uni",
      "hi",
      "wrong_class",
      "numeric",
      class(x[["hi"]])[1],
      "Validation failed for type Uni: field 'hi' must be of class numeric"
    )
  }
  if (anyNA(x[["hi"]])) {
    typr_fail(
      "Uni",
      "hi",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Uni: field 'hi' must not contain NA"
    )
  }
  if (!is.numeric(x[["lo"]])) {
    typr_fail(
      "Uni",
      "lo",
      "wrong_class",
      "numeric",
      class(x[["lo"]])[1],
      "Validation failed for type Uni: field 'lo' must be of class numeric"
    )
  }
  if (anyNA(x[["lo"]])) {
    typr_fail(
      "Uni",
      "lo",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Uni: field 'lo' must not contain NA"
    )
  }
  x
}

#' @method density Uni
`density.Uni` <- (function(d, x) {
  {
    1 |>
      as.Number() /
      {
        d[["hi", exact = TRUE]] - d[["lo", exact = TRUE]]
      }
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method cdf Uni
`cdf.Uni` <- (function(d, x) {
  {
    {
      x - d[["lo", exact = TRUE]]
    } /
      {
        d[["hi", exact = TRUE]] - d[["lo", exact = TRUE]]
      }
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method quantile Uni
`quantile.Uni` <- (function(d, p) {
  {
    d[["lo", exact = TRUE]] +
      p *
        {
          d[["hi", exact = TRUE]] - d[["lo", exact = TRUE]]
        }
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method sample Uni
`sample.Uni` <- (function(d, n) {
  {
    c(d[["lo", exact = TRUE]], d[["hi", exact = TRUE]]) |> identity()
  } |>
    identity()
}) |>
  as.Generic()

#' @method at_median ContinuousDistribution
`at_median.ContinuousDistribution` <- (function(d) {
  {
    `m` <- quantile(d, 0.5 |> as.Number()) |> as.Number()

    density(d, m) + cdf(d, m)
  } |>
    as.Number()
}) |>
  as.Generic()
#' @method at_median default
`at_median.default` <- `at_median.ContinuousDistribution`

`u` <- Uni(lo = 0 |> as.Number(), hi = 4 |> as.Number())

if (at_median(u) == 0.75 |> as.Number()) {
  {
    print("median read" |> as.Character())
  }
}
