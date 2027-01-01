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
    class(x) <- c("Box", "list")
  }
  x <- validate_Box(x)
  x <- validate(x)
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

#' @method id default
`id.default` <- (function(x) {
  {
    x
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method unbox Box
`unbox.Box` <- (function(b) {
  {
    b$v
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method apply Function12
`apply.Function12` <- (function(f, x) {
  {
    f(x)
  } |>
    as.Generic()
}) |>
  as.Generic()

#' @method adder integer
`adder.integer` <- (function(n) {
  {
    (function(x) {
      {
        x + n
      } |>
        as.Integer()
    }) |>
      as.Function4()
  } |>
    as.Function4()
}) |>
  as.Generic()

print(c(id(1L |> as.Integer())) |> identity())
print(c(id("s" |> as.Character())) |> identity())
print(c(unbox(Box(v = 7L |> as.Integer()))) |> identity())
print(c(unbox(Box(v = "boxed" |> as.Character()))) |> identity())
print(c(apply(adder(1L |> as.Integer()), 10L |> as.Integer())) |> identity())
print(
  c(apply(
    (function(x) {
      {
        "r" |> as.Character()
      } |>
        as.Character()
    }) |>
      as.Generic(),
    3L |> as.Integer()
  )) |>
    identity()
)
