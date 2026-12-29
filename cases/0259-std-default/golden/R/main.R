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
    class(x) <- c("Pt", "Default", "list")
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

#' @method default_of Pt
`default_of.Pt` <- (function(a) {
  Pt(x = 0L |> as.Integer())
}) |>
  as.Generic()

#' @method reset Default
`reset.Default` <- (function(a) {
  {
    default_of(a)
  } |>
    as.Default()
}) |>
  as.Generic()
#' @method reset default
`reset.default` <- `reset.Default`

if (reset(7L |> as.Integer()) == 0L |> as.Integer()) {
  {
    print("int default" |> as.Character())
  }
}
if (reset(2.5 |> as.Number()) == 0 |> as.Number()) {
  {
    print("num default" |> as.Character())
  }
}
if (reset("a" |> as.Character()) == "" |> as.Character()) {
  {
    print("char default" |> as.Character())
  }
}
if (reset(TRUE |> as.Boolean()) == FALSE |> as.Boolean()) {
  {
    print("bool default" |> as.Character())
  }
}
if (
  reset(Pt(x = 3L |> as.Integer()))[["x", exact = TRUE]] == 0L |> as.Integer()
) {
  {
    print("record default" |> as.Character())
  }
}
