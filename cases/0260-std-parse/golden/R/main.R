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
    class(x) <- c("Pt", "Parse", "list")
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

#' @method parse_as Pt
`parse_as.Pt` <- (function(a, s) {
  {
    structure(
      list('Some', value = Pt(x = 9L |> as.Integer())),
      class = c('Some', 'Union0', 'Union1', 'Option', 'Tag', 'list')
    )
  } |>
    as.Option()
}) |>
  as.Generic()

#' @method read Parse
`read.Parse` <- (function(a, s) {
  {
    parse_as(a, s)
  } |>
    as.Option()
}) |>
  as.Generic()
#' @method read default
`read.default` <- `read.Parse`

{
  match_val__ <- read(0L |> as.Integer(), "42" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    if (v == 42L |> as.Integer()) {
      {
        print("int parsed" |> as.Character())
      }
    }
  } else if (match_val__[[1]] == 'None') {
    print("unexpected none" |> as.Character())
  }
}
{
  match_val__ <- read(0L |> as.Integer(), "4.2" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    print("unexpected some" |> as.Character())
  } else if (match_val__[[1]] == 'None') {
    print("decimal refused" |> as.Character())
  }
}
{
  match_val__ <- read(0 |> as.Number(), "4.5" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    if (v == 4.5 |> as.Number()) {
      {
        print("num parsed" |> as.Character())
      }
    }
  } else if (match_val__[[1]] == 'None') {
    print("unexpected none" |> as.Character())
  }
}
{
  match_val__ <- read(0 |> as.Number(), "four" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    print("unexpected some" |> as.Character())
  } else if (match_val__[[1]] == 'None') {
    print("word refused" |> as.Character())
  }
}
{
  match_val__ <- read("" |> as.Character(), "s" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    if (v == "s" |> as.Character()) {
      {
        print("char parsed" |> as.Character())
      }
    }
  } else if (match_val__[[1]] == 'None') {
    print("unexpected none" |> as.Character())
  }
}
{
  match_val__ <- read(FALSE |> as.Boolean(), "true" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    if (v == TRUE |> as.Boolean()) {
      {
        print("bool parsed" |> as.Character())
      }
    }
  } else if (match_val__[[1]] == 'None') {
    print("unexpected none" |> as.Character())
  }
}
{
  match_val__ <- read(FALSE |> as.Boolean(), "yes" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    print("unexpected some" |> as.Character())
  } else if (match_val__[[1]] == 'None') {
    print("yes refused" |> as.Character())
  }
}
{
  match_val__ <- read(Pt(x = 1L |> as.Integer()), "x" |> as.Character())
  if (match_val__[[1]] == 'Some') {
    v <- match_val__[["value"]]
    if (v$x == 9L |> as.Integer()) {
      {
        print("record parsed" |> as.Character())
      }
    }
  } else if (match_val__[[1]] == 'None') {
    print("unexpected none" |> as.Character())
  }
}
