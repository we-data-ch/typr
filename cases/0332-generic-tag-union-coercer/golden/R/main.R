#' @include std.R
#' @include generic_functions.R
#' @include types.R

Err <- function(x) {
  v <- list("Err", body = x)
  typr_as_Err(v)
}
typr_as_Err <- function(x) {
  if (!inherits(x, "Err")) {
    class(x) <- c("Err", "Result", "Tag", "list")
  }
  x <- validate_Err(x)
  x <- validate(x)
  x
}
as.Err <- typr_as_Err
validate_Err <- function(x) {
  if (x[[1]] != 'Err') {
    stop("Validation failed for type Err: expected tag 'Err'")
  }

  if (is.null(x[["body"]])) {
    stop("Validation failed for type Err: missing 'body' field")
  }
  if (!is.character(x[["body"]])) {
    stop("Validation failed for type Err: body must be char")
  }
  x
}
Ok <- function(x) {
  v <- list("Ok", body = x)
  typr_as_Ok(v)
}
typr_as_Ok <- function(x) {
  if (!inherits(x, "Ok")) {
    class(x) <- c("Ok", "Result", "Tag", "list")
  }
  x <- validate_Ok(x)
  x <- validate(x)
  x
}
as.Ok <- typr_as_Ok
validate_Ok <- function(x) {
  if (x[[1]] != 'Ok') {
    stop("Validation failed for type Ok: expected tag 'Ok'")
  }

  if (is.null(x[["body"]])) {
    stop("Validation failed for type Ok: missing 'body' field")
  }
  x
}

#' @method is_ok Result
`is_ok.Result` <- (function(res) {
  {
    {
      match_val__ <- res
      if (match_val__[[1]] == 'Ok') {
        val <- match_val__[["body"]]
        TRUE |> typr_as_Boolean()
      } else if (match_val__[[1]] == 'Err') {
        msg <- match_val__[["body"]]
        FALSE |> typr_as_Boolean()
      }
    }
  } |>
    typr_as_Boolean()
}) |>
  typr_as_Generic()

#' @method make integer
`make.integer` <- (function(val) {
  {
    structure(list('Ok', body = val), class = c('Ok', 'Result', 'Tag', 'list'))
  } |>
    typr_as_Result()
}) |>
  typr_as_Generic()

print(is_ok(make(3L |> typr_as_Integer())))
print(is_ok(structure(
  list('Ok', body = 3L |> typr_as_Integer()),
  class = c('Ok', 'Result', 'Tag', 'list')
)))
