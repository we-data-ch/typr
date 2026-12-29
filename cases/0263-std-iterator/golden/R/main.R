#' @include std.R
#' @include generic_functions.R
#' @include types.R

Count <- function(n, .spread = NULL) {
  explicit <- list()
  if (!missing(n)) {
    explicit[["n"]] <- n
  }
  x <- typr_spread_record(explicit, .spread)
  as.Count(x)
}
as.Count <- function(x) {
  if (!inherits(x, "Count")) {
    class(x) <- c("Count", "Interface0", "Iterator", "list")
  }
  x <- validate_Count(x)
  x <- typr_validate(x)
  x
}
validate_Count <- function(x) {
  required_fields <- c("n")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Count: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Count", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["n"]], "integer")) {
    typr_fail(
      "Count",
      "n",
      "wrong_class",
      "integer",
      class(x[["n"]])[1],
      "Validation failed for type Count: field 'n' must be of class integer"
    )
  }
  if (anyNA(x[["n"]])) {
    typr_fail(
      "Count",
      "n",
      "na",
      "integer",
      "NA",
      "Validation failed for type Count: field 'n' must not contain NA"
    )
  }
  x
}

#' @method has_next Count
`has_next.Count` <- (function(c) {
  {
    c[["n", exact = TRUE]] > 0L |> as.Integer()
  } |>
    as.Boolean()
}) |>
  as.Generic()

#' @method current Count
`current.Count` <- (function(c) {
  {
    c[["n", exact = TRUE]]
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method advance Count
`advance.Count` <- (function(c) {
  Count(n = c[["n", exact = TRUE]] - 1L |> as.Integer())
}) |>
  as.Generic()

#' @method head Iterator
`head.Iterator` <- (function(it) {
  {
    current(it)
  } |>
    as.Generic()
}) |>
  as.Generic()
#' @method head default
`head.default` <- `head.Iterator`

#' @method sum_two Interface0
`sum_two.Interface0` <- (function(it) {
  {
    if (has_next(it)) {
      current(it) + current(advance(it))
    } else {
      0L |> as.Integer()
    }
  } |>
    as.Integer()
}) |>
  as.Generic()
#' @method sum_two default
`sum_two.default` <- `sum_two.Interface0`

`h` <- head(Count(n = 3L |> as.Integer())) |> as.Integer()

if (h == 3L |> as.Integer()) {
  {
    print("head read" |> as.Character())
  }
}
if (sum_two(Count(n = 3L |> as.Integer())) == 5L |> as.Integer()) {
  {
    print("sum iterated" |> as.Character())
  }
}
