#' @include std.R
#' @include generic_functions.R
#' @include types.R

Frame <- function(a, .spread = NULL) {
  explicit <- list()
  if (!missing(a)) {
    explicit[["a"]] <- a
  }
  x <- typr_spread_record(explicit, .spread)
  as.Frame(do.call(data.frame, c(x, list(stringsAsFactors = FALSE))))
}
as.Frame <- function(x) {
  if (!inherits(x, "Frame")) {
    class(x) <- c("Frame", "data.frame", "list")
  }
  x <- validate_Frame(x)
  x <- typr_validate(x)
  x
}
validate_Frame <- function(x) {
  if (!is.data.frame(x)) {
    typr_fail(
      "Frame",
      "",
      "wrong_class",
      "data.frame",
      class(x)[1],
      "Validation failed for type Frame: expected a data.frame"
    )
  }
  required_fields <- c("a")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Frame: missing columns: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Frame", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["a"]], "integer")) {
    typr_fail(
      "Frame",
      "a",
      "wrong_class",
      "integer",
      class(x[["a"]])[1],
      "Validation failed for type Frame: column 'a' must be of class integer"
    )
  }
  if (anyNA(x[["a"]])) {
    typr_fail(
      "Frame",
      "a",
      "na",
      "integer",
      "NA",
      "Validation failed for type Frame: column 'a' must not contain NA"
    )
  }
  x
}
#' @method cells Tabular
`cells.Tabular` <- (function(t) {
  {
    nrow(t) * ncol(t)
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method cells default
`cells.default` <- `cells.Tabular`

`f` <- data.frame(
  a = c(1L |> as.Integer(), 2L |> as.Integer(), 3L |> as.Integer()) |>
    identity()
) |>
  as.Generic() |>
  as.Frame()

if (cells(f) == 3L |> as.Integer()) {
  {
    print("alias counted" |> as.Character())
  }
}
if (
  cells(
    data.frame(
      a = c(1L |> as.Integer(), 2L |> as.Integer()) |> identity(),
      b = c("x" |> as.Character(), "y" |> as.Character()) |> identity()
    ) |>
      as.Generic()
  ) ==
    4L |> as.Integer()
) {
  {
    print("bare frame counted" |> as.Character())
  }
}
