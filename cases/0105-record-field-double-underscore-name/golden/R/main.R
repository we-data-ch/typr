#' @include std.R
#' @include generic_functions.R
#' @include types.R

Qq <- function(a.b, c, .spread = NULL) {
  explicit <- list()
  if (!missing(a.b)) {
    explicit[["a.b"]] <- a.b
  }
  if (!missing(c)) {
    explicit[["c"]] <- c
  }
  x <- typr_spread_record(explicit, .spread)
  as.Qq(x)
}
as.Qq <- function(x) {
  if (!inherits(x, "Qq")) {
    class(x) <- c("Qq", "list")
  }
  x <- validate_Qq(x)
  x <- typr_validate(x)
  x
}
validate_Qq <- function(x) {
  required_fields <- c("a.b", "c")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Qq: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Qq", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["a.b"]], "integer")) {
    typr_fail(
      "Qq",
      "a.b",
      "wrong_class",
      "integer",
      class(x[["a.b"]])[1],
      "Validation failed for type Qq: field 'a.b' must be of class integer"
    )
  }
  if (anyNA(x[["a.b"]])) {
    typr_fail(
      "Qq",
      "a.b",
      "na",
      "integer",
      "NA",
      "Validation failed for type Qq: field 'a.b' must not contain NA"
    )
  }
  if (!inherits(x[["c"]], "integer")) {
    typr_fail(
      "Qq",
      "c",
      "wrong_class",
      "integer",
      class(x[["c"]])[1],
      "Validation failed for type Qq: field 'c' must be of class integer"
    )
  }
  if (anyNA(x[["c"]])) {
    typr_fail(
      "Qq",
      "c",
      "na",
      "integer",
      "NA",
      "Validation failed for type Qq: field 'c' must not contain NA"
    )
  }
  x
}

`r` <- list(a.b = 1L |> as.Integer(), c = 2L |> as.Integer()) |> as.Record0()

`q` <- Qq(a.b = 2L |> as.Integer(), c = 3L |> as.Integer())

`q2` <- Qq(c = 4L |> as.Integer(), a.b = q[["a.b", exact = TRUE]])

`s` <- spread(r, list(d = 1L |> as.Integer()))

#' @method get_ab Qq
`get_ab.Qq` <- (function(x) {
  {
    x[["a.b", exact = TRUE]]
  } |>
    as.Integer()
}) |>
  as.Generic()

print(r[["a.b", exact = TRUE]])
print(r[["a.b", exact = TRUE]])
print(`+`(q[["a.b", exact = TRUE]], q[["a.b", exact = TRUE]]))
print(q2[["a.b", exact = TRUE]])
print(s[["a.b", exact = TRUE]])
print(get_ab(q))
`d` <- list(a.b = 8L |> as.Integer(), `_u` = 1L |> as.Integer()) |> as.Record2()

d$a.b <- 3L |> as.Integer()
print(`+`(d[["a.b", exact = TRUE]], d[["_u", exact = TRUE]]))
`m` <- {
  match_val__ <- d
  if (is.list(match_val__) && !is.null(match_val__[["a.b"]])) {
    v <- match_val__[["a.b"]]
    v
  } else {
    0L |> as.Integer()
  }
}

print(m)
