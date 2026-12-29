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
    class(x) <- c("Pt", "Parse", "Step", "list")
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

#' @method parse_from Pt
`parse_from.Pt` <- (function(a, s) {
  {
    structure(
      list('Some', value = Pt(x = 4L |> as.Integer())),
      class = c('Some', 'Union0', 'Union1', 'Option', 'Tag', 'list')
    )
  } |>
    as.Option()
}) |>
  as.Generic()

#' @method step Pt
`step.Pt` <- (function(a) {
  {
    list(
      st = Pt(x = a[["x", exact = TRUE]] + 1L |> as.Integer()),
      v = a[["x", exact = TRUE]]
    ) |>
      as.Generic()
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method reparse Parse
`reparse.Parse` <- (function(w, s) {
  {
    parse_from(w, s)
  } |>
    as.Option()
}) |>
  as.Generic()
#' @method reparse default
`reparse.default` <- `reparse.Parse`

#' @method second Step
`second.Step` <- (function(s) {
  {
    step(step(s)$st)$v
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method second default
`second.default` <- `second.Step`

{
  match_val__ <- reparse(Pt(x = 1L |> as.Integer()), "4" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    p <- match_val__[["value"]]
    print("nested self ok" |> as.Character())
  } else if (match_val__[[1]] == 'None') {
    print("none" |> as.Character())
  }
}
if (second(Pt(x = 5L |> as.Integer())) == 6L |> as.Integer()) {
  {
    print("self field ok" |> as.Character())
  }
}
