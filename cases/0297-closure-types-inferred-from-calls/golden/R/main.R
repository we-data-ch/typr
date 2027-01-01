#' @include std.R
#' @include generic_functions.R
#' @include types.R

Cat <- function(name, .spread = NULL) {
  explicit <- list()
  if (!missing(name)) {
    explicit[["name"]] <- name
  }
  x <- typr_spread_record(explicit, .spread)
  as.Cat(x)
}
as.Cat <- function(x) {
  if (!inherits(x, "Cat")) {
    class(x) <- c("Cat", "list")
  }
  x <- validate_Cat(x)
  x <- validate(x)
  x
}
validate_Cat <- function(x) {
  required_fields <- c("name")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Cat: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Cat", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["name"]], "character")) {
    typr_fail(
      "Cat",
      "name",
      "wrong_class",
      "character",
      class(x[["name"]])[1],
      "Validation failed for type Cat: field 'name' must be of class character"
    )
  }
  if (anyNA(x[["name"]])) {
    typr_fail(
      "Cat",
      "name",
      "na",
      "character",
      "NA",
      "Validation failed for type Cat: field 'name' must not contain NA"
    )
  }
  x
}

Dog <- function(age, .spread = NULL) {
  explicit <- list()
  if (!missing(age)) {
    explicit[["age"]] <- age
  }
  x <- typr_spread_record(explicit, .spread)
  as.Dog(x)
}
as.Dog <- function(x) {
  if (!inherits(x, "Dog")) {
    class(x) <- c("Dog", "list")
  }
  x <- validate_Dog(x)
  x <- validate(x)
  x
}
validate_Dog <- function(x) {
  required_fields <- c("age")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Dog: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Dog", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["age"]], "integer")) {
    typr_fail(
      "Dog",
      "age",
      "wrong_class",
      "integer",
      class(x[["age"]])[1],
      "Validation failed for type Dog: field 'age' must be of class integer"
    )
  }
  if (anyNA(x[["age"]])) {
    typr_fail(
      "Dog",
      "age",
      "na",
      "integer",
      "NA",
      "Validation failed for type Dog: field 'age' must not contain NA"
    )
  }
  x
}

#' @method ball Cat
`ball.Cat` <- (function(x) {
  {
    x$name
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method ball Dog
`ball.Dog` <- (function(x) {
  {
    x$age
  } |>
    as.Integer()
}) |>
  as.Generic()

`cat` <- Cat(name = "Tom" |> as.Character())

`dog` <- Dog(age = 3L |> as.Integer())

`play` <- function(a) {
  ball(a)
}

`name` <- play(cat) |> as.Character()

`years` <- play(dog) |> as.Integer()

print(paste("cat" |> as.Character(), name))
print(paste("dog" |> as.Character(), `+`(years, 1L |> as.Integer())))
`age` <- function(a) {
  a$age
}

`old` <- age(dog) |> as.Integer()

print(paste("field" |> as.Character(), `+`(old, 2L |> as.Integer())))
#' @method shout character
`shout.character` <- (function(s) {
  {
    s
  } |>
    as.Character()
}) |>
  as.Function31()

`echo` <- function(a) {
  shout(a)
}

`word` <- echo("hi" |> as.Character()) |> as.Character()

print(paste("single" |> as.Character(), word))
#' @method on_dog Function4
`on_dog.Function4` <- (function(fun) {
  {
    fun(dog)
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste(
  "passed" |> as.Character(),
  `+`(on_dog(play |> as.Function4()), 3L |> as.Integer())
))
#' @method pick Function6
`pick.Function6` <- (function(fun) {
  {
    fun(cat)
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method pick Function4
`pick.Function4` <- (function(fun) {
  {
    fun(dog)
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste("picked" |> as.Character(), pick(play |> as.Function4())))
`again` <- play

print(paste("alias" |> as.Character(), `+`(again(dog), 4L |> as.Integer())))
`names` <- map(typed_vec(cat, cat, dim = c(2)) |> as.Array0(), play)

print(names)
