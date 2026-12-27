#' @include std.R
#' @include generic_functions.R
#' @include types.R

Dog <- function(name, .spread = NULL) {
  explicit <- list()
  if (!missing(name)) {
    explicit[["name"]] <- name
  }
  x <- typr_spread_record(explicit, .spread)
  as.Dog(x)
}
as.Dog <- function(x) {
  if (!inherits(x, "Dog")) {
    class(x) <- c("Dog", "list")
  }
  x <- validate_Dog(x)
  x <- typr_validate(x)
  x
}
validate_Dog <- function(x) {
  required_fields <- c("name")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Dog: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Dog", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["name"]], "character")) {
    typr_fail(
      "Dog",
      "name",
      "wrong_class",
      "character",
      class(x[["name"]])[1],
      "Validation failed for type Dog: field 'name' must be of class character"
    )
  }
  if (anyNA(x[["name"]])) {
    typr_fail(
      "Dog",
      "name",
      "na",
      "character",
      "NA",
      "Validation failed for type Dog: field 'name' must not contain NA"
    )
  }
  x
}

Car <- function(wheels, .spread = NULL) {
  explicit <- list()
  if (!missing(wheels)) {
    explicit[["wheels"]] <- wheels
  }
  x <- typr_spread_record(explicit, .spread)
  as.Car(x)
}
as.Car <- function(x) {
  if (!inherits(x, "Car")) {
    class(x) <- c("Car", "list")
  }
  x <- validate_Car(x)
  x <- typr_validate(x)
  x
}
validate_Car <- function(x) {
  required_fields <- c("wheels")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Car: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Car", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["wheels"]], "integer")) {
    typr_fail(
      "Car",
      "wheels",
      "wrong_class",
      "integer",
      class(x[["wheels"]])[1],
      "Validation failed for type Car: field 'wheels' must be of class integer"
    )
  }
  if (anyNA(x[["wheels"]])) {
    typr_fail(
      "Car",
      "wheels",
      "na",
      "integer",
      "NA",
      "Validation failed for type Car: field 'wheels' must not contain NA"
    )
  }
  x
}

#' @method kind Union0
`kind.Union0` <- (function(x) {
  {
    "any" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Generic()
#' @method kind Car
`kind.Car` <- `kind.Union0`

#' @method kind Dog
`kind.Dog` <- (function(x) {
  {
    "dog" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Generic()

print(kind(Dog(name = "a" |> as.Character())))
print(kind(Car(wheels = 4L |> as.Integer())))
#' @method size Union1
`size.Union1` <- (function(x) {
  {
    7L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method size character
`size.character` <- `size.Union1`
#' @method size integer
`size.integer` <- `size.Union1`

print(size(c(1L |> as.Integer(), 2L |> as.Integer()) |> identity()))
#' @method opt Union2
`opt.Union2` <- (function(x) {
  {
    8L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method opt NULL
`opt.NULL` <- `opt.Union2`
#' @method opt integer
`opt.integer` <- `opt.Union2`

print(opt(NULL))
# a vector with missing values: `[3, int | NA]`, applied element by element
#' @method missing Union3
`missing.Union3` <- (function(x) {
  {
    9L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method missing integer
`missing.integer` <- `missing.Union3`
#' @method missing logical
`missing.logical` <- `missing.Union3`

print(vapply(
  c(1L |> as.Integer(), NA, 3L |> as.Integer()) |> identity(),
  function(.typr_x) missing(.typr_x),
  integer(1),
  USE.NAMES = FALSE
))
# a union satisfies an interface when all its members do

#' @method shown integer
`shown.integer` <- (function(x) {
  {
    "i" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method shown character
`shown.character` <- (function(x) {
  {
    "c" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Function31()

#' @method show_it Shown
`show_it.Shown` <- (function(x) {
  {
    shown(x)
  } |>
    as.Character()
}) |>
  as.Generic()
#' @method show_it default
`show_it.default` <- `show_it.Shown`

#' @method both Union4
`both.Union4` <- (function(u) {
  {
    show_it(u)
  } |>
    as.Character()
}) |>
  as.Generic()
#' @method both character
`both.character` <- `both.Union4`
#' @method both integer
`both.integer` <- `both.Union4`

print(both("z" |> as.Character()))
# a body that ignores its argument still answers once per element
#' @method nine integer
`nine.integer` <- (function(x) {
  {
    9L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()

print(vapply(
  c(1L |> as.Integer(), 2L |> as.Integer(), 3L |> as.Integer()) |> identity(),
  function(.typr_x) nine(.typr_x),
  integer(1),
  USE.NAMES = FALSE
))
