#' @include std.R
#' @include generic_functions.R
#' @include types.R

Line <- function(icpt, slope, .spread = NULL) {
  explicit <- list()
  if (!missing(icpt)) {
    explicit[["icpt"]] <- icpt
  }
  if (!missing(slope)) {
    explicit[["slope"]] <- slope
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Line(x)
}
typr_as_Line <- function(x) {
  if (!inherits(x, "Line")) {
    class(x) <- c("Line", "Interface0", "list")
  }
  x <- validate_Line(x)
  x <- validate(x)
  x
}
as.Line <- typr_as_Line
validate_Line <- function(x) {
  required_fields <- c("icpt", "slope")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Line: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Line", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["icpt"]])) {
    typr_fail(
      "Line",
      "icpt",
      "wrong_class",
      "numeric",
      class(x[["icpt"]])[1],
      "Validation failed for type Line: field 'icpt' must be of class numeric"
    )
  }
  if (anyNA(x[["icpt"]])) {
    typr_fail(
      "Line",
      "icpt",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Line: field 'icpt' must not contain NA"
    )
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

Const <- function(val, .spread = NULL) {
  explicit <- list()
  if (!missing(val)) {
    explicit[["val"]] <- val
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Const(x)
}
typr_as_Const <- function(x) {
  if (!inherits(x, "Const")) {
    class(x) <- c("Const", "Interface0", "list")
  }
  x <- validate_Const(x)
  x <- validate(x)
  x
}
as.Const <- typr_as_Const
validate_Const <- function(x) {
  required_fields <- c("val")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Const: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Const", missing, "missing_field", missing, "missing", message)
  }
  if (!is.numeric(x[["val"]])) {
    typr_fail(
      "Const",
      "val",
      "wrong_class",
      "numeric",
      class(x[["val"]])[1],
      "Validation failed for type Const: field 'val' must be of class numeric"
    )
  }
  if (anyNA(x[["val"]])) {
    typr_fail(
      "Const",
      "val",
      "na",
      "numeric",
      "NA",
      "Validation failed for type Const: field 'val' must not contain NA"
    )
  }
  x
}

#' @method predict Line
`predict.Line` <- (function(mod, xval) {
  {
    mod$slope * xval + mod$icpt
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

#' @method predict Const
`predict.Const` <- (function(mod, xval) {
  {
    mod$val
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

#' @method evaluate Interface0
`evaluate.Interface0` <- (function(mod, xval) {
  {
    predict(mod, xval)
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()
#' @method evaluate default
`evaluate.default` <- `evaluate.Interface0`

print(evaluate(
  Line(slope = 2 |> typr_as_Number(), icpt = 1001 |> typr_as_Number()),
  3 |> typr_as_Number()
))
print(evaluate(Const(val = 2009 |> typr_as_Number()), 3 |> typr_as_Number()))
