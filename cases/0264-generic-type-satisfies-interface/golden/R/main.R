#' @include std.R
#' @include generic_functions.R
#' @include types.R

Box <- function(v, .spread = NULL) {
  explicit <- list()
  if (!missing(v)) {
    explicit[["v"]] <- v
  }
  x <- typr_spread_record(explicit, .spread)
  as.Box(x)
}
as.Box <- function(x) {
  if (!inherits(x, "Box")) {
    class(x) <- c("Box", "Boxy", "list")
  }
  x <- validate_Box(x)
  x <- typr_validate(x)
  x
}
validate_Box <- function(x) {
  required_fields <- c("v")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Box: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Box", missing, "missing_field", missing, "missing", message)
  }
  x
}

#' @method get_it Box
`get_it.Box` <- (function(b) {
  {
    b[["v", exact = TRUE]]
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method read Boxy
`read.Boxy` <- (function(a) {
  {
    get_it(a)
  } |>
    as.Generic()
}) |>
  as.Generic()
#' @method read default
`read.default` <- `read.Boxy`

`n` <- read(Box(v = 1L |> as.Integer())) |> as.Integer()

`s` <- read(Box(v = "a" |> as.Character())) |> as.Character()

if (n == 1L |> as.Integer()) {
  {
    print("box int read" |> as.Character())
  }
}
if (s == "a" |> as.Character()) {
  {
    print("box char read" |> as.Character())
  }
}
