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
    class(x) <- c("Pt", "list")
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

Qt <- function(y, .spread = NULL) {
  explicit <- list()
  if (!missing(y)) {
    explicit[["y"]] <- y
  }
  x <- typr_spread_record(explicit, .spread)
  as.Qt(x)
}
as.Qt <- function(x) {
  if (!inherits(x, "Qt")) {
    class(x) <- c("Qt", "list")
  }
  x <- validate_Qt(x)
  x <- typr_validate(x)
  x
}
validate_Qt <- function(x) {
  required_fields <- c("y")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Qt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Qt", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["y"]], "integer")) {
    typr_fail(
      "Qt",
      "y",
      "wrong_class",
      "integer",
      class(x[["y"]])[1],
      "Validation failed for type Qt: field 'y' must be of class integer"
    )
  }
  if (anyNA(x[["y"]])) {
    typr_fail(
      "Qt",
      "y",
      "na",
      "integer",
      "NA",
      "Validation failed for type Qt: field 'y' must not contain NA"
    )
  }
  x
}

#' @method == Pt
`==.Pt` <- (function(a, b) {
  {
    a[["x", exact = TRUE]] == b[["x", exact = TRUE]]
  } |>
    as.Boolean()
}) |>
  as.Generic()

#' @method < Qt
`<.Qt` <- (function(a, k) {
  {
    a[["y", exact = TRUE]] < k
  } |>
    as.Boolean()
}) |>
  as.Generic()

`a` <- Pt(x = 1L |> as.Integer())

`b` <- Pt(x = 2L |> as.Integer())

`same` <- vec_apply(
  `==`,
  typed_vec(a, b, dim = c(2)) |> as.Array0(),
  typed_vec(a, a, dim = c(2)) |> as.Array0()
)

`to_one` <- vec_apply(`==`, typed_vec(a, b, dim = c(2)) |> as.Array0(), a)

`below` <- `<`(Qt(y = 1L |> as.Integer()), 2L |> as.Integer()) |> as.Boolean()

if (same[[1L |> as.Integer()]] && !same[[2L |> as.Integer()]]) {
  {
    print("two arrays ok" |> as.Character())
  }
}
if (to_one[[1L |> as.Integer()]] && !to_one[[2L |> as.Integer()]]) {
  {
    print("array and value ok" |> as.Character())
  }
}
if (below) {
  {
    print("mixed operands ok" |> as.Character())
  }
}
