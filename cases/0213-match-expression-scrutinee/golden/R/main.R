#' @include std.R
#' @include generic_functions.R
#' @include types.R

Green <- function() {
  x <- list("Green")
  as.Green(x)
}
as.Green <- function(x) {
  if (!inherits(x, "Green")) {
    class(x) <- c("Green", "Color", "Tag", "list")
  }
  x <- validate_Green(x)
  x <- typr_validate(x)
  x
}
validate_Green <- function(x) {
  if (x[[1]] != 'Green') {
    stop("Validation failed for type Green: expected tag 'Green'")
  }

  x
}
Red <- function() {
  x <- list("Red")
  as.Red(x)
}
as.Red <- function(x) {
  if (!inherits(x, "Red")) {
    class(x) <- c("Red", "Color", "Tag", "list")
  }
  x <- validate_Red(x)
  x <- typr_validate(x)
  x
}
validate_Red <- function(x) {
  if (x[[1]] != 'Red') {
    stop("Validation failed for type Red: expected tag 'Red'")
  }

  x
}

#' @method pick integer
`pick.integer` <- (function(n) {
  {
    if (n > 0L |> as.Integer()) {
      structure(list('Red'), class = c('Red', 'Color', 'Tag', 'list'))
    } else {
      structure(list('Green'), class = c('Green', 'Color', 'Tag', 'list'))
    }
  } |>
    as.Color()
}) |>
  as.Generic()

#' @method a integer
`a.integer` <- (function(n) {
  {
    {
      match_val__ <- pick(n)
      if (match_val__[[1]] == 'Red') {
        1L |> as.Integer()
      } else if (match_val__[[1]] == 'Green') {
        2L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method b integer
`b.integer` <- (function(n) {
  {
    {
      match_val__ <- n + 1L |> as.Integer()
      if (isTRUE(match_val__ == 1L)) {
        "un" |> as.Character()
      } else {
        "autre" |> as.Character()
      }
    }
  } |>
    as.Character()
}) |>
  as.Generic()

Pt <- function(c, .spread = NULL) {
  explicit <- list()
  if (!missing(c)) {
    explicit[["c"]] <- c
  }
  x <- typr_spread_record(explicit, .spread)
  as.Pt(x)
}
as.Pt <- function(x) {
  if (!inherits(x, "Pt")) {
    class(x) <- c("Pt", "list")
  }
  x <- validate_Pt(x)
  x <- typr_validate(x)
  x
}
validate_Pt <- function(x) {
  required_fields <- c("c")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pt: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pt", missing, "missing_field", missing, "missing", message)
  }
  x
}

#' @method e Pt
`e.Pt` <- (function(p) {
  {
    {
      match_val__ <- p$c
      if (match_val__[[1]] == 'Red') {
        1L |> as.Integer()
      } else if (match_val__[[1]] == 'Green') {
        2L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method f integer
`f.integer` <- (function(n) {
  {
    {
      match_val__ <- pick(n)
      if (match_val__[[1]] == 'Red') {
        1L |> as.Integer()
      } else if (match_val__[[1]] == 'Green') {
        2L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method g integer
`g.integer` <- (function(n) {
  {
    {
      match_val__ <- pick(n)
      if (match_val__[[1]] == 'Red') {
        1L |> as.Integer()
      } else if (match_val__[[1]] == 'Green') {
        2L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method h integer
`h.integer` <- (function(n) {
  {
    {
      match_val__ <- {
        n
      }
      if (isTRUE(match_val__ == 1L)) {
        1L |> as.Integer()
      } else {
        0L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method i integer
`i.integer` <- (function(n) {
  {
    {
      match_val__ <- if (n > 0L |> as.Integer()) {
        1L |> as.Integer()
      } else {
        0L |> as.Integer()
      }
      if (isTRUE(match_val__ == 1L)) {
        1L |> as.Integer()
      } else {
        0L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

#' @method j integer
`j.integer` <- (function(n) {
  {
    {
      match_val__ <- {
        match_val__ <- n
        if (isTRUE(match_val__ == 0L)) {
          1L |> as.Integer()
        } else {
          0L |> as.Integer()
        }
      }
      if (isTRUE(match_val__ == 1L)) {
        10L |> as.Integer()
      } else {
        20L |> as.Integer()
      }
    }
  } |>
    as.Integer()
}) |>
  as.Generic()

print(a(1L |> as.Integer()))
print(b(0L |> as.Integer()))
print(e(Pt(c = pick(0L |> as.Integer()))))
print(f(0L |> as.Integer()))
print(g(1L |> as.Integer()))
print(h(1L |> as.Integer()))
print(i(-1L |> as.Integer()))
print(j(0L |> as.Integer()))
