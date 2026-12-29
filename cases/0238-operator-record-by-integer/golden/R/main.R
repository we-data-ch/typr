#' @include std.R
#' @include generic_functions.R
#' @include types.R

Money <- function(c, .spread = NULL) {
  explicit <- list()
  if (!missing(c)) {
    explicit[["c"]] <- c
  }
  x <- typr_spread_record(explicit, .spread)
  as.Money(x)
}
as.Money <- function(x) {
  if (!inherits(x, "Money")) {
    class(x) <- c("Money", "Scale", "list")
  }
  x <- validate_Money(x)
  x <- typr_validate(x)
  x
}
validate_Money <- function(x) {
  required_fields <- c("c")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Money: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Money", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["c"]], "integer")) {
    typr_fail(
      "Money",
      "c",
      "wrong_class",
      "integer",
      class(x[["c"]])[1],
      "Validation failed for type Money: field 'c' must be of class integer"
    )
  }
  if (anyNA(x[["c"]])) {
    typr_fail(
      "Money",
      "c",
      "na",
      "integer",
      "NA",
      "Validation failed for type Money: field 'c' must not contain NA"
    )
  }
  x
}

Rate <- function(r, .spread = NULL) {
  explicit <- list()
  if (!missing(r)) {
    explicit[["r"]] <- r
  }
  x <- typr_spread_record(explicit, .spread)
  as.Rate(x)
}
as.Rate <- function(x) {
  if (!inherits(x, "Rate")) {
    class(x) <- c("Rate", "list")
  }
  x <- validate_Rate(x)
  x <- typr_validate(x)
  x
}
validate_Rate <- function(x) {
  required_fields <- c("r")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Rate: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Rate", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["r"]], "integer")) {
    typr_fail(
      "Rate",
      "r",
      "wrong_class",
      "integer",
      class(x[["r"]])[1],
      "Validation failed for type Rate: field 'r' must be of class integer"
    )
  }
  if (anyNA(x[["r"]])) {
    typr_fail(
      "Rate",
      "r",
      "na",
      "integer",
      "NA",
      "Validation failed for type Rate: field 'r' must not contain NA"
    )
  }
  x
}


#' @method * Money
`*.Money` <- (function(a, k) {
  Money(c = a[["c", exact = TRUE]] * k)
}) |>
  as.Generic()

#' @method < Money
`<.Money` <- (function(a, k) {
  {
    a[["c", exact = TRUE]] < k
  } |>
    as.Boolean()
}) |>
  as.Generic()

#' @method + Money
`+.Money` <- (function(a, b) {
  Money(c = a[["c", exact = TRUE]] + b[["r", exact = TRUE]])
}) |>
  as.Generic()

#' @method + Rate
`+.Rate` <- (function(a, k) {
  Rate(r = a[["r", exact = TRUE]] + k)
}) |>
  as.Generic()

#' @method twice Scale
`twice.Scale` <- (function(a) {
  {
    a * 2L |> as.Integer()
  } |>
    as.Scale()
}) |>
  as.Generic()
#' @method twice default
`twice.default` <- `twice.Scale`

`m` <- `*`(Money(c = 2L |> as.Integer()), 3L |> as.Integer())

if (m[["c", exact = TRUE]] == 6L |> as.Integer()) {
  {
    print("record times int ok" |> as.Character())
  }
}
`below` <- `<`(Money(c = 5L |> as.Integer()), 7L |> as.Integer()) |>
  as.Boolean()

if (below) {
  {
    print("record below int ok" |> as.Character())
  }
}
`s` <- `+`(Money(c = 2L |> as.Integer()), Rate(r = 5L |> as.Integer()))

if (s[["c", exact = TRUE]] == 7L |> as.Integer()) {
  {
    print("two overloaded records ok" |> as.Character())
  }
}
`ms` <- vec_apply(
  `*`,
  typed_vec(
    Money(c = 1L |> as.Integer()),
    Money(c = 2L |> as.Integer()),
    dim = c(2)
  ) |>
    as.Array0(),
  3L |> as.Integer()
)

if (ms[[2L |> as.Integer()]][["c", exact = TRUE]] == 6L |> as.Integer()) {
  {
    print("lifted ok" |> as.Character())
  }
}
`t` <- twice(Money(c = 4L |> as.Integer()))

if (t[["c", exact = TRUE]] == 8L |> as.Integer()) {
  {
    print("generic body ok" |> as.Character())
  }
}
