#' @include std.R
#' @include generic_functions.R
#' @include types.R

# Public operators and `length`: the primitives stay usable inside and outside.
Bank <- new.env(parent = emptyenv())
local({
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
      class(x) <- c("Money", "list")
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

  #' @export
  #' @method * Money
  `*.Money` <- (function(a, b) {
    Money(c = a[["c", exact = TRUE]] * b[["c", exact = TRUE]])
  }) |>
    as.Generic()

  #' @export
  #' @method < Money
  `<.Money` <- (function(a, b) {
    {
      a[["c", exact = TRUE]] < b[["c", exact = TRUE]]
    } |>
      as.Boolean()
  }) |>
    as.Generic()

  #' @param a \code{Money}
  #' @return \code{int}
  #' @export
  #' @method length Money
  `length.Money` <- (function(a) {
    {
      99L |> as.Integer()
    } |>
      as.Integer()
  }) |>
    as.Generic()

  Bank$Money <- Money
  Bank$`*.Money` <- `*.Money`
  registerS3method("*", "Money", `*.Money`)
  Bank$`<.Money` <- `<.Money`
  registerS3method("<", "Money", `<.Money`)
  Bank$length.Money <- length.Money
  registerS3method("length", "Money", length.Money)
})
Bank$`*` <- `*`
`*.Money` <- Bank$`*.Money`
Bank$`<` <- `<`
`<.Money` <- Bank$`<.Money`
Bank$length <- length
length.Money <- Bank$length.Money
Money <- Bank$Money
`*` <- Bank$`*`
`<` <- Bank$`<`
`m` <- Money(c = 4L |> as.Integer())

`k` <- `*`(m, m)

if (k[["c", exact = TRUE]] == 16L |> as.Integer()) {
  {
    print("record product ok" |> as.Character())
  }
}
if (m < k) {
  {
    print("record comparison ok" |> as.Character())
  }
}
`n` <- `*`(2L |> as.Integer(), 3L |> as.Integer())

if (n == 6L |> as.Integer()) {
  {
    print("int product ok" |> as.Character())
  }
}
if (1L |> as.Integer() < 2L |> as.Integer()) {
  {
    print("int comparison ok" |> as.Character())
  }
}
if (
  length(
    c(1L |> as.Integer(), 2L |> as.Integer(), 3L |> as.Integer()) |> identity()
  ) ==
    3L |> as.Integer()
) {
  {
    print("vector length ok" |> as.Character())
  }
}
# A private operator stays usable by its module, and so does the primitive.
square <- function(x, ...) UseMethod("square")
twice <- function(x, ...) UseMethod("twice")
Shop <- new.env(parent = emptyenv())
local({
  Price <- function(p, .spread = NULL) {
    explicit <- list()
    if (!missing(p)) {
      explicit[["p"]] <- p
    }
    x <- typr_spread_record(explicit, .spread)
    as.Price(x)
  }
  as.Price <- function(x) {
    if (!inherits(x, "Price")) {
      class(x) <- c("Price", "list")
    }
    x <- validate_Price(x)
    x <- typr_validate(x)
    x
  }
  validate_Price <- function(x) {
    required_fields <- c("p")
    missing_fields <- setdiff(required_fields, names(x))
    if (length(missing_fields) > 0) {
      missing <- missing_fields[[1]]
      message <- paste0(
        "Validation failed for type Price: missing fields: ",
        paste(missing_fields, collapse = ", ")
      )
      typr_fail("Price", missing, "missing_field", missing, "missing", message)
    }
    if (!inherits(x[["p"]], "integer")) {
      typr_fail(
        "Price",
        "p",
        "wrong_class",
        "integer",
        class(x[["p"]])[1],
        "Validation failed for type Price: field 'p' must be of class integer"
      )
    }
    if (anyNA(x[["p"]])) {
      typr_fail(
        "Price",
        "p",
        "na",
        "integer",
        "NA",
        "Validation failed for type Price: field 'p' must not contain NA"
      )
    }
    x
  }

  #' @method * Price
  `*.Price` <- (function(a, b) {
    Price(p = a[["p", exact = TRUE]] * b[["p", exact = TRUE]])
  }) |>
    as.Generic()

  #' @param a \code{Price}
  #' @return \code{Price}
  #' @export
  #' @method square Price
  `square.Price` <- (function(a) {
    a * a
  }) |>
    as.Generic()

  #' @param a \code{int}
  #' @return \code{int}
  #' @export
  #' @method twice integer
  `twice.integer` <- (function(a) {
    {
      a * 2L |> as.Integer()
    } |>
      as.Integer()
  }) |>
    as.Function5()

  Shop$Price <- Price
  registerS3method("*", "Price", `*.Price`)
  Shop$square.Price <- square.Price
  registerS3method("square", "Price", square.Price)
  Shop$twice.integer <- twice.integer
  registerS3method("twice", "integer", twice.integer)
})
Shop$square <- square
square.Price <- Shop$square.Price
Shop$twice <- twice
twice.integer <- Shop$twice.integer
Price <- Shop$Price
square <- Shop$square
twice <- Shop$twice
`s` <- square(Price(p = 5L |> as.Integer()))

if (s[["p", exact = TRUE]] == 25L |> as.Integer()) {
  {
    print("private operator ok" |> as.Character())
  }
}
if (twice(4L |> as.Integer()) == 8L |> as.Integer()) {
  {
    print("private module int ok" |> as.Character())
  }
}
# A union first parameter: one method per member, with a valid R name.
Mix <- new.env(parent = emptyenv())
local({
  Left <- function(a, .spread = NULL) {
    explicit <- list()
    if (!missing(a)) {
      explicit[["a"]] <- a
    }
    x <- typr_spread_record(explicit, .spread)
    as.Left(x)
  }
  as.Left <- function(x) {
    if (!inherits(x, "Left")) {
      class(x) <- c("Left", "list")
    }
    x <- validate_Left(x)
    x <- typr_validate(x)
    x
  }
  validate_Left <- function(x) {
    required_fields <- c("a")
    missing_fields <- setdiff(required_fields, names(x))
    if (length(missing_fields) > 0) {
      missing <- missing_fields[[1]]
      message <- paste0(
        "Validation failed for type Left: missing fields: ",
        paste(missing_fields, collapse = ", ")
      )
      typr_fail("Left", missing, "missing_field", missing, "missing", message)
    }
    if (!inherits(x[["a"]], "integer")) {
      typr_fail(
        "Left",
        "a",
        "wrong_class",
        "integer",
        class(x[["a"]])[1],
        "Validation failed for type Left: field 'a' must be of class integer"
      )
    }
    if (anyNA(x[["a"]])) {
      typr_fail(
        "Left",
        "a",
        "na",
        "integer",
        "NA",
        "Validation failed for type Left: field 'a' must not contain NA"
      )
    }
    x
  }

  Right <- function(b, .spread = NULL) {
    explicit <- list()
    if (!missing(b)) {
      explicit[["b"]] <- b
    }
    x <- typr_spread_record(explicit, .spread)
    as.Right(x)
  }
  as.Right <- function(x) {
    if (!inherits(x, "Right")) {
      class(x) <- c("Right", "list")
    }
    x <- validate_Right(x)
    x <- typr_validate(x)
    x
  }
  validate_Right <- function(x) {
    required_fields <- c("b")
    missing_fields <- setdiff(required_fields, names(x))
    if (length(missing_fields) > 0) {
      missing <- missing_fields[[1]]
      message <- paste0(
        "Validation failed for type Right: missing fields: ",
        paste(missing_fields, collapse = ", ")
      )
      typr_fail("Right", missing, "missing_field", missing, "missing", message)
    }
    if (!inherits(x[["b"]], "integer")) {
      typr_fail(
        "Right",
        "b",
        "wrong_class",
        "integer",
        class(x[["b"]])[1],
        "Validation failed for type Right: field 'b' must be of class integer"
      )
    }
    if (anyNA(x[["b"]])) {
      typr_fail(
        "Right",
        "b",
        "na",
        "integer",
        "NA",
        "Validation failed for type Right: field 'b' must not contain NA"
      )
    }
    x
  }

  Left <- function(a) {
    structure(list(a = a), class = c("Left", "Side", "list"))
  }
  Right <- function(b) {
    structure(list(b = b), class = c("Right", "Side", "list"))
  }

  #' @export
  #' @method + Union0
  `+.Union0` <- (function(x, y) {
    {
      y + 1L |> as.Integer()
    } |>
      as.Integer()
  }) |>
    as.Generic()
  #' @method + Left
  `+.Left` <- `+.Union0`
  #' @method + Right
  `+.Right` <- `+.Union0`

  Mix$Left <- Left
  Mix$Right <- Right
  Mix$`+.Union0` <- `+.Union0`
  registerS3method("+", "Union0", `+.Union0`)
  Mix$`+.Left` <- `+.Left`
  Mix$`+.Right` <- `+.Right`
})
Mix$`+` <- `+`
`+.Union0` <- Mix$`+.Union0`
`+.Left` <- Mix$`+.Left`
`+.Right` <- Mix$`+.Right`
Left <- Mix$Left
`+` <- Mix$`+`
`l` <- Left(a = 4L |> as.Integer())

if (l + 2L |> as.Integer() == 3L |> as.Integer()) {
  {
    print("union operator ok" |> as.Character())
  }
}
