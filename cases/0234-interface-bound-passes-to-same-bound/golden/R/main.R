#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pt <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  as.Pt(x)
}
as.Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "Eab", "Ea", "Eb", "list")
  }
  x <- validate_Pt(x)
  x <- typr_validate(x)
  x
}
validate_Pt <- function(x) {
  required_fields <- c("x")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pt", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Pt",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Pt: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Pt",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Pt: field 'x' must not contain NA"
    )
  }
  x
}

#' @method ma Pt
`ma.Pt` <- (function(a) {
  {
    1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method mb Pt
`mb.Pt` <- (function(a) {
  {
    2L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method use_a Ea
`use_a.Ea` <- (function(a) {
  {
    ma(a)
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method use_a default
`use_a.default` <- `use_a.Ea`

#' @method same_bound Ea
`same_bound.Ea` <- (function(a) {
  {
    use_a(a) + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method same_bound default
`same_bound.default` <- `same_bound.Ea`

#' @method wider_bound default
`wider_bound.default` <- (function(a) {
  {
    use_a(a) + mb(a)
  } |>
    as.Integer()
}) |>
  as.Generic()

`ok` <- `&&`(
  same_bound(Pt(x = 1L |> as.Integer())) == 2L |> as.Integer(),
  wider_bound(Pt(x = 1L |> as.Integer())) == 3L |> as.Integer()
)

if (ok) {
  {
    print("bounds compose" |> as.Character())
  }
} else {
  print("bounds broken" |> as.Character())
}
