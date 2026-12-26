source('std.R', echo = FALSE)
source('generic_functions.R')
source('types.R')

Position <- function(x, y, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  if (!missing(y)) {
    explicit[["y"]] <- y
  }
  x <- typr_spread_record(explicit, .spread)
  as.Position(x)
}
as.Position <- function(x) {
  if (!inherits(x, "Position")) {
    class(x) <- c("Position", "list")
  }
  x <- validate_Position(x)
  x <- typr_validate(x)
  x
}
validate_Position <- function(x) {
  required_fields <- c("x", "y")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Position: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Position", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Position",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Position: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Position",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Position: field 'x' must not contain NA"
    )
  }
  if (!inherits(x[["y"]], "integer")) {
    typr_fail(
      "Position",
      "y",
      "wrong_class",
      "integer",
      class(x[["y"]])[1],
      "Validation failed for type Position: field 'y' must be of class integer"
    )
  }
  if (anyNA(x[["y"]])) {
    typr_fail(
      "Position",
      "y",
      "na",
      "integer",
      "NA",
      "Validation failed for type Position: field 'y' must not contain NA"
    )
  }
  x
}

`move.Position` <- (function(self, dx, dy) {
  Position(x = self$x + dx, y = self$y + dy)
}) |>
  as.Generic()

Player <- function(coords, name, .spread = NULL) {
  explicit <- list()
  if (!missing(coords)) {
    explicit[["coords"]] <- coords
  }
  if (!missing(name)) {
    explicit[["name"]] <- name
  }
  x <- typr_spread_record(explicit, .spread)
  as.Player(x)
}
as.Player <- function(x) {
  if (!inherits(x, "Player")) {
    class(x) <- c("Player", "list")
  }
  x <- validate_Player(x)
  x <- typr_validate(x)
  x
}
validate_Player <- function(x) {
  required_fields <- c("coords", "name")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Player: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Player", missing, "missing_field", missing, "missing", message)
  }
  typr_check_fields(
    x[["coords"]],
    c("x", "y"),
    "Validation failed for type Player: field 'coords'"
  )
  if (!inherits(x[["coords"]][["x"]], "integer")) {
    typr_fail(
      "Player",
      "coords$x",
      "wrong_class",
      "integer",
      class(x[["coords"]][["x"]])[1],
      "Validation failed for type Player: field 'coords$x' must be of class integer"
    )
  }
  if (anyNA(x[["coords"]][["x"]])) {
    typr_fail(
      "Player",
      "coords$x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Player: field 'coords$x' must not contain NA"
    )
  }
  if (!inherits(x[["coords"]][["y"]], "integer")) {
    typr_fail(
      "Player",
      "coords$y",
      "wrong_class",
      "integer",
      class(x[["coords"]][["y"]])[1],
      "Validation failed for type Player: field 'coords$y' must be of class integer"
    )
  }
  if (anyNA(x[["coords"]][["y"]])) {
    typr_fail(
      "Player",
      "coords$y",
      "na",
      "integer",
      "NA",
      "Validation failed for type Player: field 'coords$y' must not contain NA"
    )
  }
  if (!inherits(x[["name"]], "character")) {
    typr_fail(
      "Player",
      "name",
      "wrong_class",
      "character",
      class(x[["name"]])[1],
      "Validation failed for type Player: field 'name' must be of class character"
    )
  }
  if (anyNA(x[["name"]])) {
    typr_fail(
      "Player",
      "name",
      "na",
      "character",
      "NA",
      "Validation failed for type Player: field 'name' must not contain NA"
    )
  }
  x
}

`move.Player` <- (function(self, dx, dy) {
  Player(coords = move(self$coords, dx, dy), .spread = self)
}) |>
  as.Generic()

`c1` <- Player(
  coords = Position(x = 0L |> as.Integer(), y = 0L |> as.Integer()),
  name = "Hero" |> as.Character()
)

`c2` <- move(c1, 0L |> as.Integer(), 1L |> as.Integer())

print(c2$coords$y)
print(c2$name)
