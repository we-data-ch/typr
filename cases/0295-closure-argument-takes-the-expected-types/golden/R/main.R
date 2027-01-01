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

#' @method on_dog Function2
`on_dog.Function2` <- (function(fun) {
  {
    fun(dog)
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste(
  "implicit" |> as.Character(),
  on_dog(
    (function(a) {
      ball(a)
    }) |>
      as.Function2()
  )
))
print(paste(
  "field" |> as.Character(),
  on_dog(
    (function(a) {
      `+`(a$age, 1L |> as.Integer())
    }) |>
      as.Function2()
  )
))
print(paste(
  "annotated" |> as.Character(),
  on_dog(
    (function(pet) {
      `+`(ball(pet), 2L |> as.Integer())
    }) |>
      as.Function2()
  )
))
`named` <- function(pet) {
  ball(pet) + 3L |> as.Integer()
}

print(paste("named" |> as.Character(), on_dog(named |> as.Function2())))
#' @method wrap integer
`wrap.integer` <- (function(step) {
  {
    on_dog(
      (function(a) {
        ball(a) + step
      }) |>
        as.Function2()
    )
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste("captured" |> as.Character(), wrap(4L |> as.Integer())))
# The result of the closure picks the signature.
#' @method pick Function5
`pick.Function5` <- (function(fun) {
  {
    fun(cat)
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method pick Function2
`pick.Function2` <- (function(fun) {
  {
    fun(dog)
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste(
  "picked" |> as.Character(),
  pick(
    (function(a) {
      `+`(ball(a), 5L |> as.Integer())
    }) |>
      as.Function2()
  )
))
#' @method feed Dog
`feed.Dog` <- (function(pet, fun, extra) {
  {
    fun(pet) + extra
  } |>
    as.Integer()
}) |>
  as.Generic()

print(paste(
  "second" |> as.Character(),
  feed(
    dog,
    function(a) {
      ball(a)
    },
    10L |> as.Integer()
  )
))
#' @method apply_two Function0
`apply_two.Function0` <- (function(fun) {
  {
    fun(3L |> as.Integer(), 4L |> as.Integer())
  } |>
    as.Integer()
}) |>
  as.Generic()

`plus` <- function(a, b) {
  a + b
}

print(paste("bounded" |> as.Character(), apply_two(plus |> as.Function0())))
