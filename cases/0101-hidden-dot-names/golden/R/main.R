#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pt <- function(.secret, x, .spread = NULL) {
  explicit <- list()
  if (!missing(.secret)) {
    explicit[[".secret"]] <- .secret
  }
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Pt(x)
}
typr_as_Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "list")
  }
  x <- validate_Pt(x)
  x <- validate(x)
  x
}
as.Pt <- typr_as_Pt
validate_Pt <- function(x) {
  required_fields <- c(".secret", "x")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pt", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[[".secret"]], "integer")) {
    typr_fail(
      "Pt",
      ".secret",
      "wrong_class",
      "integer",
      class(x[[".secret"]])[1],
      "Validation failed for type Pt: field '.secret' must be of class integer"
    )
  }
  if (anyNA(x[[".secret"]])) {
    typr_fail(
      "Pt",
      ".secret",
      "na",
      "integer",
      "NA",
      "Validation failed for type Pt: field '.secret' must not contain NA"
    )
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

#' @method .norm Pt
`.norm.Pt` <- (function(p) {
  {
    p[['x']] + p[['.secret']]
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method .twice integer
`.twice.integer` <- (function(a) {
  {
    a * 2L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Function1()

`.cache` <- 20L |> typr_as_Integer()

`p` <- Pt(x = 1L |> typr_as_Integer(), .secret = 41L |> typr_as_Integer())

print(.norm(p))
print(.norm(p))
print(.twice(.cache))
Seg <- function(a, b, .spread = NULL) {
  explicit <- list()
  if (!missing(a)) {
    explicit[["a"]] <- a
  }
  if (!missing(b)) {
    explicit[["b"]] <- b
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Seg(x)
}
typr_as_Seg <- function(x) {
  if (!inherits(x, "Seg")) {
    class(x) <- c("Seg", "list")
  }
  x <- validate_Seg(x)
  x <- validate(x)
  x
}
as.Seg <- typr_as_Seg
validate_Seg <- function(x) {
  required_fields <- c("a", "b")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Seg: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Seg", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["a"]], "integer")) {
    typr_fail(
      "Seg",
      "a",
      "wrong_class",
      "integer",
      class(x[["a"]])[1],
      "Validation failed for type Seg: field 'a' must be of class integer"
    )
  }
  if (anyNA(x[["a"]])) {
    typr_fail(
      "Seg",
      "a",
      "na",
      "integer",
      "NA",
      "Validation failed for type Seg: field 'a' must not contain NA"
    )
  }
  if (!inherits(x[["b"]], "integer")) {
    typr_fail(
      "Seg",
      "b",
      "wrong_class",
      "integer",
      class(x[["b"]])[1],
      "Validation failed for type Seg: field 'b' must be of class integer"
    )
  }
  if (anyNA(x[["b"]])) {
    typr_fail(
      "Seg",
      "b",
      "na",
      "integer",
      "NA",
      "Validation failed for type Seg: field 'b' must not contain NA"
    )
  }
  x
}

#' @method .norm Seg
`.norm.Seg` <- (function(s) {
  {
    s[['b']] - s[['a']]
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

print(.norm(Seg(a = 2L |> typr_as_Integer(), b = 9L |> typr_as_Integer())))
