#' @include std.R
#' @include generic_functions.R
#' @include types.R

Stack <- function(items, .spread = NULL) {
  explicit <- list()
  if (!missing(items)) {
    explicit[["items"]] <- items
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Stack(x)
}
typr_as_Stack <- function(x) {
  if (!inherits(x, "Stack")) {
    class(x) <- c("Stack", "Indexed", "list")
  }
  x <- validate_Stack(x)
  x <- validate(x)
  x
}
as.Stack <- typr_as_Stack
validate_Stack <- function(x) {
  required_fields <- c("items")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Stack: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Stack", missing, "missing_field", missing, "missing", message)
  }
  v1 <- typr_atomic(.subset2(x, "items"))
  if (length(v1) > 0) {
    if (
      !(is.integer(v1) ||
        (is.numeric(v1) && all(v1 == trunc(v1), na.rm = TRUE)))
    ) {
      typr_fail(
        "Stack",
        "items",
        "wrong_class",
        "integer",
        class(v1)[1],
        "Validation failed for type Stack: field 'items' must be of class integer"
      )
    }
    if (anyNA(v1)) {
      typr_fail(
        "Stack",
        "items",
        "na",
        "integer",
        "NA",
        "Validation failed for type Stack: field 'items' must not contain NA"
      )
    }
  }
  x
}

#' @method [[ Stack
`[[.Stack` <- (function(stk, pos) {
  {
    `elems` <- stk$items

    elems[[pos]] + 100L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

#' @method [[<- Stack
`[[<-.Stack` <- (function(stk, pos, val) {
  Stack(items = set_at(stk$items, pos, val))
}) |>
  typr_as_Generic()

#' @method [ Stack
`[.Stack` <- (function(stk, pos) {
  Stack(items = stk$items[pos])
}) |>
  typr_as_Generic()

#' @method first Indexed
`first.Indexed` <- (function(src) {
  {
    src[[1L |> typr_as_Integer()]]
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()
#' @method first default
`first.default` <- `first.Indexed`

`stk` <- Stack(
  items = c(
    1L |> typr_as_Integer(),
    2L |> typr_as_Integer(),
    3L |> typr_as_Integer()
  ) |>
    identity()
)

print(stk[[1L |> typr_as_Integer()]])
print(stk[[2L |> typr_as_Integer()]])
stk <- `[[<-`(stk, 1L |> typr_as_Integer(), 50L |> typr_as_Integer())
print(first(stk))
print(.subset2(
  stk[seq(
    2L |> typr_as_Integer(),
    3L |> typr_as_Integer(),
    1L |> typr_as_Integer()
  )],
  'items'
))
Token <- function(x) {
  typr_as_Token(x)
}
typr_as_Token <- function(x) {
  if (!inherits(x, "Token")) {
    class(x) <- c("Token", class(x))
  }
  x <- validate_Token(x)
  x <- validate(x)
  x
}
as.Token <- typr_as_Token
validate_Token <- function(x) {
  if (!(is.integer(x) || (is.numeric(x) && all(x == trunc(x))))) {
    stop("Validation failed for type Token: expected an integer vector")
  }
  x
}
#' @method [[ Token
`[[.Token` <- (function(tok, pos) {
  {
    777L |> typr_as_Integer()
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

`tok` <- validate_Token(c(1L |> typr_as_Integer(), 2L |> typr_as_Integer())) |>
  typr_as_Token()

print(tok[[1L |> typr_as_Integer()]])
