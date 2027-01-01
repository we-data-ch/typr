#' @include std.R
#' @include generic_functions.R
#' @include types.R

Money <- function(cents, .spread = NULL) {
  explicit <- list()
  if (!missing(cents)) {
    explicit[["cents"]] <- cents
  }
  x <- typr_spread_record(explicit, .spread)
  as.Money(x)
}
as.Money <- function(x) {
  if (!inherits(x, "Money")) {
    class(x) <- c("Money", "list")
  }
  x <- validate_Money(x)
  x <- validate(x)
  x
}
validate_Money <- function(x) {
  required_fields <- c("cents")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Money: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Money", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["cents"]], "integer")) {
    typr_fail(
      "Money",
      "cents",
      "wrong_class",
      "integer",
      class(x[["cents"]])[1],
      "Validation failed for type Money: field 'cents' must be of class integer"
    )
  }
  if (anyNA(x[["cents"]])) {
    typr_fail(
      "Money",
      "cents",
      "na",
      "integer",
      "NA",
      "Validation failed for type Money: field 'cents' must not contain NA"
    )
  }
  x
}

#' @method + Money
`+.Money` <- (function(left, right) {
  Money(cents = left$cents + right$cents)
}) |>
  as.Generic()

`coin` <- Money(cents = 1L |> as.Integer())

`plus` <- function(a, b) {
  a + b
}

`add` <- function(a, b) {
  a + b
}

`total` <- plus(1L |> as.Integer(), 2L |> as.Integer()) |> as.Integer()

`purse` <- plus(coin, coin) |> as.Money()

`pairs` <- plus(
  c(1L |> as.Integer(), 2L |> as.Integer()) |> identity(),
  c(3L |> as.Integer(), 4L |> as.Integer()) |> identity()
) |>
  identity()

# Two operators on one parameter: `Add & Mul`, inferred or written by hand.
`muladd` <- function(a, b) {
  a * a + b
}

#' @method square default
`square.default` <- (function(left, right) {
  {
    left * left + right
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method make_adder integer
`make_adder.integer` <- (function(step) {
  {
    function(a) {
      a + step
    }
  } |>
    as.Function2()
}) |>
  as.Generic()

`shift` <- make_adder(10L |> as.Integer())

print(paste("total" |> as.Character(), total))
print(paste("purse" |> as.Character(), purse$cents))
print(paste("pairs" |> as.Character(), pairs))
print(paste(
  "muladd" |> as.Character(),
  muladd(2L |> as.Integer(), 3L |> as.Integer())
))
print(paste(
  "square" |> as.Character(),
  square(2 |> as.Number(), 0.5 |> as.Number())
))
print(paste("shift" |> as.Character(), shift(1L |> as.Integer())))
print(paste(
  "reduce" |> as.Character(),
  reduce(
    c(1L |> as.Integer(), 2L |> as.Integer(), 3L |> as.Integer()) |> identity(),
    plus
  )
))
print(paste(
  "named like a std function" |> as.Character(),
  reduce(c(4L |> as.Integer(), 5L |> as.Integer()) |> identity(), add)
))
