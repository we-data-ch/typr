#' @include std.R
#' @include generic_functions.R
#' @include types.R

Bag <- function(a, b, .spread = NULL) {
  explicit <- list()
  if (!missing(a)) {
    explicit[["a"]] <- a
  }
  if (!missing(b)) {
    explicit[["b"]] <- b
  }
  x <- typr_spread_record(explicit, .spread)
  as.Bag(x)
}
as.Bag <- function(x) {
  if (!inherits(x, "Bag")) {
    class(x) <- c("Bag", "Foldable", "Interface0", "list")
  }
  x <- validate_Bag(x)
  x <- typr_validate(x)
  x
}
validate_Bag <- function(x) {
  required_fields <- c("a", "b")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Bag: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Bag", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["a"]], "integer")) {
    typr_fail(
      "Bag",
      "a",
      "wrong_class",
      "integer",
      class(x[["a"]])[1],
      "Validation failed for type Bag: field 'a' must be of class integer"
    )
  }
  if (anyNA(x[["a"]])) {
    typr_fail(
      "Bag",
      "a",
      "na",
      "integer",
      "NA",
      "Validation failed for type Bag: field 'a' must not contain NA"
    )
  }
  if (!inherits(x[["b"]], "integer")) {
    typr_fail(
      "Bag",
      "b",
      "wrong_class",
      "integer",
      class(x[["b"]])[1],
      "Validation failed for type Bag: field 'b' must be of class integer"
    )
  }
  if (anyNA(x[["b"]])) {
    typr_fail(
      "Bag",
      "b",
      "na",
      "integer",
      "NA",
      "Validation failed for type Bag: field 'b' must not contain NA"
    )
  }
  x
}

#' @method fold_with Bag
`fold_with.Bag` <- (function(s, z, f) {
  {
    f(f(z, s[["a", exact = TRUE]]), s[["b", exact = TRUE]])
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method total Interface0
`total.Interface0` <- (function(s) {
  {
    fold_with(
      s,
      0L |> as.Integer(),
      (function(acc, x) {
        {
          acc + x
        } |>
          as.Integer()
      }) |>
        as.Function0()
    )
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method total default
`total.default` <- `total.Interface0`

#' @method count Foldable
`count.Foldable` <- (function(s) {
  {
    fold_with(
      s,
      0L |> as.Integer(),
      (function(acc, x) {
        {
          acc + 1L |> as.Integer()
        } |>
          as.Integer()
      }) |>
        as.Generic()
    )
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method count default
`count.default` <- `count.Foldable`

#' @method show Interface0
`show.Interface0` <- (function(s) {
  {
    fold_with(
      s,
      "sum" |> as.Character(),
      (function(acc, x) {
        {
          acc
        } |>
          as.Character()
      }) |>
        as.Generic()
    )
  } |>
    as.Character()
}) |>
  as.Generic()
#' @method show default
`show.default` <- `show.Interface0`

`bag` <- Bag(a = 1L |> as.Integer(), b = 2L |> as.Integer())

if (total(bag) == 3L |> as.Integer() && count(bag) == 2L |> as.Integer()) {
  {
    print("int folded" |> as.Character())
  }
}
if (show(bag) == "sum" |> as.Character()) {
  {
    print("char folded" |> as.Character())
  }
}
