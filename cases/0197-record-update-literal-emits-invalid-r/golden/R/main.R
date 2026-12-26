#' @include std.R
#' @include generic_functions.R
#' @include types.R

Settings <- function(level, verbose, .spread = NULL) {
  explicit <- list()
  if (!missing(level)) {
    explicit[["level"]] <- level
  }
  if (!missing(verbose)) {
    explicit[["verbose"]] <- verbose
  }
  x <- typr_spread_record(explicit, .spread)
  as.Settings(x)
}
as.Settings <- function(x) {
  if (!inherits(x, "Settings")) {
    class(x) <- c("Settings", "list")
  }
  x <- validate_Settings(x)
  x <- typr_validate(x)
  x
}
validate_Settings <- function(x) {
  required_fields <- c("level", "verbose")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Settings: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Settings", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["level"]], "integer")) {
    typr_fail(
      "Settings",
      "level",
      "wrong_class",
      "integer",
      class(x[["level"]])[1],
      "Validation failed for type Settings: field 'level' must be of class integer"
    )
  }
  if (anyNA(x[["level"]])) {
    typr_fail(
      "Settings",
      "level",
      "na",
      "integer",
      "NA",
      "Validation failed for type Settings: field 'level' must not contain NA"
    )
  }
  if (!inherits(x[["verbose"]], "logical")) {
    typr_fail(
      "Settings",
      "verbose",
      "wrong_class",
      "logical",
      class(x[["verbose"]])[1],
      "Validation failed for type Settings: field 'verbose' must be of class logical"
    )
  }
  if (anyNA(x[["verbose"]])) {
    typr_fail(
      "Settings",
      "verbose",
      "na",
      "logical",
      "NA",
      "Validation failed for type Settings: field 'verbose' must not contain NA"
    )
  }
  x
}

`s` <- list(verbose = TRUE |> as.Boolean(), level = 1L |> as.Integer()) |>
  as.Generic() |>
  as.Settings()

`quiet` <- spread(s, list(verbose = FALSE |> as.Boolean()))
