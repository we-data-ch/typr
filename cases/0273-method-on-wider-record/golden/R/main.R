#' @include std.R
#' @include generic_functions.R
#' @include types.R

Named <- function(name, .spread = NULL) {
  explicit <- list()
  if (!missing(name)) {
    explicit[["name"]] <- name
  }
  x <- typr_spread_record(explicit, .spread)
  as.Named(x)
}
as.Named <- function(x) {
  if (!inherits(x, "Named")) {
    class(x) <- c("Named", "Labelled", "list")
  }
  x <- validate_Named(x)
  x <- typr_validate(x)
  x
}
validate_Named <- function(x) {
  required_fields <- c("name")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Named: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Named", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["name"]], "character")) {
    typr_fail(
      "Named",
      "name",
      "wrong_class",
      "character",
      class(x[["name"]])[1],
      "Validation failed for type Named: field 'name' must be of class character"
    )
  }
  if (anyNA(x[["name"]])) {
    typr_fail(
      "Named",
      "name",
      "na",
      "character",
      "NA",
      "Validation failed for type Named: field 'name' must not contain NA"
    )
  }
  x
}

Cat <- function(lives, name, .spread = NULL) {
  explicit <- list()
  if (!missing(lives)) {
    explicit[["lives"]] <- lives
  }
  if (!missing(name)) {
    explicit[["name"]] <- name
  }
  x <- typr_spread_record(explicit, .spread)
  as.Cat(x)
}
as.Cat <- function(x) {
  if (!inherits(x, "Cat")) {
    class(x) <- c("Cat", "Named", "Labelled", "list")
  }
  x <- validate_Cat(x)
  x <- typr_validate(x)
  x
}
validate_Cat <- function(x) {
  required_fields <- c("lives", "name")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Cat: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Cat", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["lives"]], "integer")) {
    typr_fail(
      "Cat",
      "lives",
      "wrong_class",
      "integer",
      class(x[["lives"]])[1],
      "Validation failed for type Cat: field 'lives' must be of class integer"
    )
  }
  if (anyNA(x[["lives"]])) {
    typr_fail(
      "Cat",
      "lives",
      "na",
      "integer",
      "NA",
      "Validation failed for type Cat: field 'lives' must not contain NA"
    )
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

Dog <- function(age, name, .spread = NULL) {
  explicit <- list()
  if (!missing(age)) {
    explicit[["age"]] <- age
  }
  if (!missing(name)) {
    explicit[["name"]] <- name
  }
  x <- typr_spread_record(explicit, .spread)
  as.Dog(x)
}
as.Dog <- function(x) {
  if (!inherits(x, "Dog")) {
    class(x) <- c("Dog", "Named", "Labelled", "list")
  }
  x <- validate_Dog(x)
  x <- typr_validate(x)
  x
}
validate_Dog <- function(x) {
  required_fields <- c("age", "name")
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


#' @method label Named
`label.Named` <- (function(n) {
  {
    "wide" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method label Dog
`label.Dog` <- (function(d) {
  {
    "own" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method tag Labelled
`tag.Labelled` <- (function(x) {
  {
    label(x)
  } |>
    as.Character()
}) |>
  as.Generic()
#' @method tag default
`tag.default` <- `tag.Labelled`

if (
  tag(Cat(name = "tom" |> as.Character(), lives = 9L |> as.Integer())) ==
    "wide" |> as.Character()
) {
  {
    print("wider method read" |> as.Character())
  }
}
if (
  tag(Dog(name = "rex" |> as.Character(), age = 3L |> as.Integer())) ==
    "own" |> as.Character()
) {
  {
    print("own method wins" |> as.Character())
  }
}
