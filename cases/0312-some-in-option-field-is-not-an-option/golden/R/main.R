#' @include std.R
#' @include generic_functions.R
#' @include types.R

Node <- function(nxt, v, .spread = NULL) {
  explicit <- list()
  if (!missing(nxt)) {
    explicit[["nxt"]] <- nxt
  }
  if (!missing(v)) {
    explicit[["v"]] <- v
  }
  x <- typr_spread_record(explicit, .spread)
  typr_as_Node(x)
}
typr_as_Node <- function(x) {
  if (!inherits(x, "Node")) {
    class(x) <- c("Node", "list")
  }
  x <- validate_Node(x)
  x <- validate(x)
  x
}
as.Node <- typr_as_Node
validate_Node <- function(x) {
  required_fields <- c("nxt", "v")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Node: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Node", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["v"]], "integer")) {
    typr_fail(
      "Node",
      "v",
      "wrong_class",
      "integer",
      class(x[["v"]])[1],
      "Validation failed for type Node: field 'v' must be of class integer"
    )
  }
  if (anyNA(x[["v"]])) {
    typr_fail(
      "Node",
      "v",
      "na",
      "integer",
      "NA",
      "Validation failed for type Node: field 'v' must not contain NA"
    )
  }
  x
}

`n2` <- Node(
  v = 1L |> typr_as_Integer(),
  nxt = structure(
    list('Some', body = 42L |> typr_as_Integer()),
    class = c('Some', 'Option', 'Tag', 'list')
  )
)

print(paste0("val=" |> typr_as_Character(), unwrap(n2$nxt)))
