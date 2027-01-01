#' @include std.R
#' @include generic_functions.R
#' @include types.R

Tab <- function(col.y, colx, .spread = NULL) {
  explicit <- list()
  if (!missing(col.y)) {
    explicit[["col.y"]] <- col.y
  }
  if (!missing(colx)) {
    explicit[["colx"]] <- colx
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Tab(do.call(data.frame, c(x, list(stringsAsFactors = FALSE))))
}
typr_as_Tab <- function(x) {
  if (!inherits(x, "Tab")) {
    class(x) <- c("Tab", "data.frame", "list")
  }
  x <- validate_Tab(x)
  x <- validate(x)
  x
}
as.Tab <- typr_as_Tab
validate_Tab <- function(x) {
  if (!is.data.frame(x)) {
    typr_fail(
      "Tab",
      "",
      "wrong_class",
      "data.frame",
      class(x)[1],
      "Validation failed for type Tab: expected a data.frame"
    )
  }
  required_fields <- c("col.y", "colx")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Tab: missing columns: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Tab", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["col.y"]], "character")) {
    typr_fail(
      "Tab",
      "col.y",
      "wrong_class",
      "character",
      class(x[["col.y"]])[1],
      "Validation failed for type Tab: column 'col.y' must be of class character"
    )
  }
  if (anyNA(x[["col.y"]])) {
    typr_fail(
      "Tab",
      "col.y",
      "na",
      "character",
      "NA",
      "Validation failed for type Tab: column 'col.y' must not contain NA"
    )
  }
  if (!inherits(x[["colx"]], "integer")) {
    typr_fail(
      "Tab",
      "colx",
      "wrong_class",
      "integer",
      class(x[["colx"]])[1],
      "Validation failed for type Tab: column 'colx' must be of class integer"
    )
  }
  if (anyNA(x[["colx"]])) {
    typr_fail(
      "Tab",
      "colx",
      "na",
      "integer",
      "NA",
      "Validation failed for type Tab: column 'colx' must not contain NA"
    )
  }
  if (nrow(x) != 2) {
    stop(paste0(
      "Validation failed for type Tab: expected 2 rows, got ",
      nrow(x)
    ))
  }
  x
}
`t` <- Tab(
  colx = c(1L |> typr_as_Integer(), 2L |> typr_as_Integer()) |> identity(),
  col.y = c("a" |> typr_as_Character(), "b" |> typr_as_Character()) |>
    identity()
)

`a` <- t[['colx']] |> identity()

print(a)
print(t[['col.y']])
print(`+`(sum(t[['colx']]), sum(t$colx)))
