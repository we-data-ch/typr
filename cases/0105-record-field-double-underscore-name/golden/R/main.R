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
  typr_as_Qq(x)
}
typr_as_Qq <- function(x) {
  if (!inherits(x, "Qq")) {
    class(x) <- c("Qq", "list")
  }
  x <- validate_Qq(x)
  x <- validate(x)
  x
}
as.Qq <- typr_as_Qq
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

`r` <- list(a.b = 1L |> typr_as_Integer(), c = 2L |> typr_as_Integer()) |>
  typr_as_Record0()

`q` <- Qq(a.b = 2L |> typr_as_Integer(), c = 3L |> typr_as_Integer())

`q2` <- Qq(c = 4L |> typr_as_Integer(), a.b = q$a.b)

`s` <- spread(r, list(d = 1L |> typr_as_Integer()))

#' @method get_ab Qq
`get_ab.Qq` <- (function(x) {
  {
    x[['a.b']]
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

print(r[['a.b']])
print(r$a.b)
print(`+`(q[['a.b']], q$a.b))
print(q2[['a.b']])
print(s[['a.b']])
print(get_ab(q))
`d` <- list(a.b = 8L |> typr_as_Integer(), `_u` = 1L |> typr_as_Integer()) |>
  typr_as_Record2()

d$a.b <- 3L |> typr_as_Integer()
print(`+`(d[['a.b']], d[['_u']]))
`m` <- {
  match_val__ <- d
  if (is.list(match_val__) && !is.null(match_val__[["a.b"]])) {
    v <- match_val__[["a.b"]]
    v
  } else {
    0L |> typr_as_Integer()
  }
}

print(m)
