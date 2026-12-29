#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pt <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  as.Pt(x)
}
as.Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "Sg", "list")
  }
  x <- validate_Pt(x)
  x <- typr_validate(x)
  x
}
validate_Pt <- function(x) {
  required_fields <- c("x")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pt", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Pt",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Pt: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Pt",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Pt: field 'x' must not contain NA"
    )
  }
  x
}

#' @method cmb Pt
`cmb.Pt` <- (function(a, b) {
  Pt(x = a[["x", exact = TRUE]] + b[["x", exact = TRUE]])
}) |>
  as.Generic()

#' @method count_any Array0
`count_any.Array0` <- (function(v) {
  {
    length(v)
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method count_any default
`count_any.default` <- `count_any.Array0`

#' @method count_sg Array0
`count_sg.Array0` <- (function(v) {
  {
    length(v)
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method count_sg default
`count_sg.default` <- `count_sg.Array0`

if (
  count_any(c(1L |> as.Integer(), 2L |> as.Integer()) |> identity()) ==
    2L |> as.Integer()
) {
  {
    print("generic elements ok" |> as.Character())
  }
}
if (
  count_sg(
    typed_vec(
      Pt(x = 1L |> as.Integer()),
      Pt(x = 2L |> as.Integer()),
      dim = c(2)
    ) |>
      as.Generic()
  ) ==
    2L |> as.Integer()
) {
  {
    print("bounded elements ok" |> as.Character())
  }
}
