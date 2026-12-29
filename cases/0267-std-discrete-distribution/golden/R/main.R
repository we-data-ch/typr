#' @include std.R
#' @include generic_functions.R
#' @include types.R

Coin <- function(p, .spread = NULL) {
  explicit <- list()
  if (!missing(p)) {
    explicit[["p"]] <- p
  }
  x <- typr_spread_record(explicit, .spread)
  as.Coin(x)
}
as.Coin <- function(x) {
  if (!inherits(x, "Coin")) {
    class(x) <- c("Coin", "DiscreteDistribution", "list")
  }
  x <- validate_Coin(x)
  x <- typr_validate(x)
  x
}
validate_Coin <- function(x) {
  required_fields <- c("p")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Coin: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Coin", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["p"]])) {
    typr_fail(
      "Coin",
      "p",
      "wrong_class",
      "numeric",
      class(x[["p"]])[1],
      "Validation failed for type Coin: field 'p' must be of class numeric"
    )
  }
  if (anyNA(x[["p"]])) {
    typr_fail(
      "Coin",
      "p",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Coin: field 'p' must not contain NA"
    )
  }
  x
}

#' @method mass Coin
`mass.Coin` <- (function(c, k) {
  {
    if (k == 1L |> as.Integer()) {
      c[["p", exact = TRUE]]
    } else {
      1 |> as.Number() - c[["p", exact = TRUE]]
    }
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method cdf Coin
`cdf.Coin` <- (function(c, x) {
  {
    if (x < 1 |> as.Number()) {
      1 |> as.Number() - c[["p", exact = TRUE]]
    } else {
      1 |> as.Number()
    }
  } |>
    as.Number()
}) |>
  as.Generic()

#' @method quantile Coin
`quantile.Coin` <- (function(c, p) {
  {
    if (p > 1 |> as.Number() - c[["p", exact = TRUE]]) {
      1L |> as.Integer()
    } else {
      0L |> as.Integer()
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method sample Coin
`sample.Coin` <- (function(c, n) {
  {
    c(0L |> as.Integer(), 1L |> as.Integer()) |> identity()
  } |>
    identity()
}) |>
  as.Generic()

#' @method success DiscreteDistribution
`success.DiscreteDistribution` <- (function(d) {
  {
    mass(d, quantile(d, 0.9 |> as.Number()))
  } |>
    as.Number()
}) |>
  as.Generic()
#' @method success default
`success.default` <- `success.DiscreteDistribution`

if (success(Coin(p = 0.25 |> as.Number())) == 0.25 |> as.Number()) {
  {
    print("mass read" |> as.Character())
  }
}
