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
    class(x) <- c("Pt", "Display", "list")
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

#' @method display Pt
`display.Pt` <- (function(a) {
  {
    "a point" |> as.Character()
  } |>
    as.Character()
}) |>
  as.Generic()

#' @method show Display
`show.Display` <- (function(a) {
  {
    display(a)
  } |>
    as.Character()
}) |>
  as.Generic()
#' @method show default
`show.default` <- `show.Display`

if (show(1L |> as.Integer()) == "1" |> as.Character()) {
  {
    print("int shown" |> as.Character())
  }
}
if (show(2.5 |> as.Number()) == "2.5" |> as.Character()) {
  {
    print("num shown" |> as.Character())
  }
}
if (show("a" |> as.Character()) == "a" |> as.Character()) {
  {
    print("char shown" |> as.Character())
  }
}
if (show(TRUE |> as.Boolean()) == "TRUE" |> as.Character()) {
  {
    print("bool shown" |> as.Character())
  }
}
if (show(Pt(x = 1L |> as.Integer())) == "a point" |> as.Character()) {
  {
    print("record shown" |> as.Character())
  }
}
