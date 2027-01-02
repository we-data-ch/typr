#' @include std.R
#' @include generic_functions.R
#' @include types.R

Add <- function(x) {
  v <- list("Add", body = x)
  typr_as_Add(v)
}
typr_as_Add <- function(x) {
  if (!inherits(x, "Add")) {
    class(x) <- c("Add", "Expr", "Tag", "list")
  }
  x <- validate_Add(x)
  x <- validate(x)
  x
}
as.Add <- typr_as_Add
validate_Add <- function(x) {
  if (x[[1]] != 'Add') {
    stop("Validation failed for type Add: expected tag 'Add'")
  }

  if (is.null(x[["body"]])) {
    stop("Validation failed for type Add: missing 'body' field")
  }
  x
}
Num <- function(x) {
  v <- list("Num", body = x)
  typr_as_Num(v)
}
typr_as_Num <- function(x) {
  if (!inherits(x, "Num")) {
    class(x) <- c("Num", "Expr", "Tag", "list")
  }
  x <- validate_Num(x)
  x <- validate(x)
  x
}
as.Num <- typr_as_Num
validate_Num <- function(x) {
  if (x[[1]] != 'Num') {
    stop("Validation failed for type Num: expected tag 'Num'")
  }

  if (is.null(x[["body"]])) {
    stop("Validation failed for type Num: missing 'body' field")
  }
  if (!is.numeric(x[["body"]])) {
    stop("Validation failed for type Num: body must be num")
  }
  x
}

#' @method evalu Expr
`evalu.Expr` <- (function(ex) {
  {
    {
      match_val__ <- ex
      if (match_val__[[1]] == 'Num') {
        val <- match_val__[["body"]]
        val
      } else if (match_val__[[1]] == 'Add') {
        pair <- match_val__[["body"]]
        evalu(pair$lhs) + evalu(pair$rhs)
      }
    }
  } |>
    typr_as_Number()
}) |>
  typr_as_Generic()

print(evalu(structure(
  list(
    'Add',
    body = list(
      lhs = structure(
        list('Num', body = 1001 |> typr_as_Number()),
        class = c('Num', 'Expr', 'Tag', 'list')
      ),
      rhs = structure(
        list(
          'Add',
          body = list(
            lhs = structure(
              list('Num', body = 2 |> typr_as_Number()),
              class = c('Num', 'Expr', 'Tag', 'list')
            ),
            rhs = structure(
              list('Num', body = 3 |> typr_as_Number()),
              class = c('Num', 'Expr', 'Tag', 'list')
            )
          ) |>
            typr_as_Generic()
        ),
        class = c('Add', 'Expr', 'Tag', 'list')
      )
    ) |>
      typr_as_Generic()
  ),
  class = c('Add', 'Expr', 'Tag', 'list')
)))
Succ <- function(x) {
  v <- list("Succ", body = x)
  typr_as_Succ(v)
}
typr_as_Succ <- function(x) {
  if (!inherits(x, "Succ")) {
    class(x) <- c("Succ", "Peano", "Tag", "list")
  }
  x <- validate_Succ(x)
  x <- validate(x)
  x
}
as.Succ <- typr_as_Succ
validate_Succ <- function(x) {
  if (x[[1]] != 'Succ') {
    stop("Validation failed for type Succ: expected tag 'Succ'")
  }

  if (is.null(x[["body"]])) {
    stop("Validation failed for type Succ: missing 'body' field")
  }
  validate_Peano(x[["body"]])
  x
}
Zero <- function() {
  x <- list("Zero")
  typr_as_Zero(x)
}
typr_as_Zero <- function(x) {
  if (!inherits(x, "Zero")) {
    class(x) <- c("Zero", "Peano", "Tag", "list")
  }
  x <- validate_Zero(x)
  x <- validate(x)
  x
}
as.Zero <- typr_as_Zero
validate_Zero <- function(x) {
  if (x[[1]] != 'Zero') {
    stop("Validation failed for type Zero: expected tag 'Zero'")
  }

  x
}

#' @method depth Peano
`depth.Peano` <- (function(pe) {
  {
    {
      match_val__ <- pe
      if (match_val__[[1]] == 'Zero') {
        2000L |> typr_as_Integer()
      } else if (match_val__[[1]] == 'Succ') {
        prev <- match_val__[["body"]]
        depth(prev) + 1L |> typr_as_Integer()
      }
    }
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

print(depth(structure(
  list(
    'Succ',
    body = structure(
      list(
        'Succ',
        body = structure(
          list('Zero'),
          class = c('Zero', 'Peano', 'Tag', 'list')
        )
      ),
      class = c('Succ', 'Peano', 'Tag', 'list')
    )
  ),
  class = c('Succ', 'Peano', 'Tag', 'list')
)))
