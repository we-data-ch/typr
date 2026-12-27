#' @include std.R
#' @include generic_functions.R
#' @include types.R

Pos <- function(x, .spread = NULL) {
  explicit <- list()
  if (!missing(x)) {
    explicit[["x"]] <- x
  }
  x <- typr_spread_record(explicit, .spread)
  as.Pos(x)
}
as.Pos <- function(x) {
  if (!inherits(x, "Pos")) {
    class(x) <- c("Pos", "list")
  }
  x <- validate_Pos(x)
  x <- typr_validate(x)
  x
}
validate_Pos <- function(x) {
  required_fields <- c("x")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Pos: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Pos", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["x"]], "integer")) {
    typr_fail(
      "Pos",
      "x",
      "wrong_class",
      "integer",
      class(x[["x"]])[1],
      "Validation failed for type Pos: field 'x' must be of class integer"
    )
  }
  if (anyNA(x[["x"]])) {
    typr_fail(
      "Pos",
      "x",
      "na",
      "integer",
      "NA",
      "Validation failed for type Pos: field 'x' must not contain NA"
    )
  }
  x
}

Mat <- function(x) {
  if (!inherits(x, "typed_vec")) {
    x <- typed_vec(x)
  }
  as.Mat(x)
}
as.Mat <- function(x) {
  if (!inherits(x, "Mat")) {
    class(x) <- c("Mat", "Array5", "Array6", "Array0", class(x))
  }
  x <- validate_Mat(x)
  x <- typr_validate(x)
  x
}
validate_Mat <- function(x) {
  if (!inherits(x, "typed_vec")) {
    stop("Validation failed for type Mat: expected typed_vec")
  }
  if (length(x) != 2) {
    stop(paste0(
      "Validation failed for type Mat: expected length 2, got ",
      length(x)
    ))
  }
  x
}
Grid <- function(cells, .spread = NULL) {
  explicit <- list()
  if (!missing(cells)) {
    explicit[["cells"]] <- cells
  }
  x <- typr_spread_record(explicit, .spread)
  as.Grid(x)
}
as.Grid <- function(x) {
  if (!inherits(x, "Grid")) {
    class(x) <- c("Grid", "list")
  }
  x <- validate_Grid(x)
  x <- typr_validate(x)
  x
}
validate_Grid <- function(x) {
  required_fields <- c("cells")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Grid: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Grid", missing, "missing_field", missing, "missing", message)
  }
  typr_check_refinement(
    "Grid",
    "cells",
    "length(2)",
    "Validation failed for type Grid: field 'cells'",
    typr_refine_length(typr_unwrap(x[["cells"]]), 2L, "validate_Grid"),
    x[["cells"]]
  )
  for (v1 in typr_elements(x[["cells"]])) {
    typr_check_refinement(
      "Grid",
      "cells",
      "length(2)",
      "Validation failed for type Grid: field 'cells'",
      typr_refine_length(typr_unwrap(v1), 2L, "validate_Grid"),
      v1
    )
    v2 <- typr_atomic(v1)
    if (length(v2) > 0) {
      if (
        !(is.integer(v2) ||
          (is.numeric(v2) && all(v2 == trunc(v2), na.rm = TRUE)))
      ) {
        typr_fail(
          "Grid",
          "cells",
          "wrong_class",
          "integer",
          class(v2)[1],
          "Validation failed for type Grid: field 'cells' must be of class integer"
        )
      }
      if (anyNA(v2)) {
        typr_fail(
          "Grid",
          "cells",
          "na",
          "integer",
          "NA",
          "Validation failed for type Grid: field 'cells' must not contain NA"
        )
      }
    }
  }
  x
}

`p` <- Pos(x = 1L |> as.Integer())

`q` <- Pos(x = 2L |> as.Integer())

# A literal has the same rows as an array built from variables
`m` <- typed_vec(
  c(3L |> as.Integer(), 4L |> as.Integer()),
  c(5L |> as.Integer(), 6L |> as.Integer()),
  dim = c(2, 2)
) |>
  as.Mat()

`a` <- c(3L |> as.Integer(), 4L |> as.Integer()) |> identity()

`b` <- c(5L |> as.Integer(), 6L |> as.Integer()) |> identity()

`n` <- typed_vec(a, b, dim = c(2, 2)) |> as.Mat()

`row` <- m[[1L |> as.Integer()]] |> identity()

print(row)
print(length(m))
print(map(m, function(r) {
  sum(r)
}))
print(m)
print(n)
print(sum(m))
print(extend(m, c(7L |> as.Integer(), 8L |> as.Integer()) |> identity()))
# Three levels
`cube` <- typed_vec(
  typed_vec(
    c(1L |> as.Integer(), 2L |> as.Integer()),
    c(3L |> as.Integer(), 4L |> as.Integer()),
    dim = c(2, 2)
  ),
  typed_vec(
    c(5L |> as.Integer(), 6L |> as.Integer()),
    c(7L |> as.Integer(), 8L |> as.Integer()),
    dim = c(2, 2)
  ),
  dim = c(2, 2, 2)
) |>
  as.Array0()

`face` <- cube[[2L |> as.Integer()]]

print(face[[1L |> as.Integer()]])
# Rows of records, written as literals or as variables
`grid` <- typed_vec(
  typed_vec(p, q, dim = c(2)),
  typed_vec(q, p, dim = c(2)),
  dim = c(2, 2)
) |>
  as.Array1()

`line` <- grid[[1L |> as.Integer()]]

`cell` <- line[[2L |> as.Integer()]]

print(cell[["x", exact = TRUE]])
`r1` <- typed_vec(p, q, dim = c(2)) |> as.Array4()

`r2` <- typed_vec(q, p, dim = c(2)) |> as.Array4()

`both` <- typed_vec(r1, r2, dim = c(2, 2)) |> as.Array1()

`second` <- both[[2L |> as.Integer()]]

`first_cell` <- second[[1L |> as.Integer()]]

print(first_cell[["x", exact = TRUE]])
# Declared lengths count rows
`k` <- Mat(typed_vec(
  c(1L |> as.Integer(), 2L |> as.Integer()),
  c(3L |> as.Integer(), 4L |> as.Integer()),
  dim = c(2, 2)
))

print(length(k))
`g` <- Grid(
  cells = typed_vec(
    c(1L |> as.Integer(), 2L |> as.Integer()),
    c(3L |> as.Integer(), 4L |> as.Integer()),
    dim = c(2, 2)
  ) |>
    as.Mat()
)

`cells` <- g[["cells", exact = TRUE]]

print(cells[[2L |> as.Integer()]])
print(
  typed_vec(typed_vec(dim = c(0)), typed_vec(dim = c(0)), dim = c(2, 0)) |>
    as.Array5()
)
