#' @include std.R
#' @include generic_functions.R
#' @include types.R
#' @include color.R
new_circle <- function(x, ...) UseMethod("new_circle")
circle <- new.env(parent = emptyenv())
local({
Color <- color$Color
Circle <- function(fill, id, position, radius, stroke, .spread = NULL) {
  explicit <- list()
  if (!missing(fill)) explicit[["fill"]] <- fill
  if (!missing(id)) explicit[["id"]] <- id
  if (!missing(position)) explicit[["position"]] <- position
  if (!missing(radius)) explicit[["radius"]] <- radius
  if (!missing(stroke)) explicit[["stroke"]] <- stroke
  x <- typr_spread_record(explicit, .spread)
  typr_as_Circle(x)
}
typr_as_Circle <- function(x) {
  if (!inherits(x, "Circle")) class(x) <- c("Circle", "Position", "Object", "list")
  x <- validate_Circle(x)
  x <- validate(x)
  x
}
as.Circle <- typr_as_Circle
validate_Circle <- function(x) {
  required_fields <- c("fill", "id", "position", "radius", "stroke")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Circle: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Circle", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["fill"]], "character")) typr_fail("Circle", "fill", "wrong_class", "character", class(x[["fill"]])[1], "Validation failed for type Circle: field 'fill' must be of class character")
  if (anyNA(x[["fill"]])) typr_fail("Circle", "fill", "na", "character", "NA", "Validation failed for type Circle: field 'fill' must not contain NA")
  if (!inherits(x[["id"]], "character")) typr_fail("Circle", "id", "wrong_class", "character", class(x[["id"]])[1], "Validation failed for type Circle: field 'id' must be of class character")
  if (anyNA(x[["id"]])) typr_fail("Circle", "id", "na", "character", "NA", "Validation failed for type Circle: field 'id' must not contain NA")
  typr_check_refinement("Circle", "position", "length(2)", "Validation failed for type Circle: field 'position'", typr_refine_length(typr_unwrap(x[["position"]]), 2L, "validate_Circle"), x[["position"]])
  v1 <- typr_atomic(x[["position"]])
  if (length(v1) > 0) {
    if (!(is.integer(v1) || (is.numeric(v1) && all(v1 == trunc(v1), na.rm = TRUE)))) typr_fail("Circle", "position", "wrong_class", "integer", class(v1)[1], "Validation failed for type Circle: field 'position' must be of class integer")
    if (anyNA(v1)) typr_fail("Circle", "position", "na", "integer", "NA", "Validation failed for type Circle: field 'position' must not contain NA")
  }
  if (!inherits(x[["radius"]], "integer")) typr_fail("Circle", "radius", "wrong_class", "integer", class(x[["radius"]])[1], "Validation failed for type Circle: field 'radius' must be of class integer")
  if (anyNA(x[["radius"]])) typr_fail("Circle", "radius", "na", "integer", "NA", "Validation failed for type Circle: field 'radius' must not contain NA")
  if (!inherits(x[["stroke"]], "character")) typr_fail("Circle", "stroke", "wrong_class", "character", class(x[["stroke"]])[1], "Validation failed for type Circle: field 'stroke' must be of class character")
  if (anyNA(x[["stroke"]])) typr_fail("Circle", "stroke", "na", "character", "NA", "Validation failed for type Circle: field 'stroke' must not contain NA")
  x
}

#' @method new_circle character
`new_circle.character` <- (function(id, r) {
Circle(id = id, position = c(0L |> typr_as_Integer(), 0L |> typr_as_Integer()), radius = r, stroke = "#000000" |> typr_as_Character(), fill = "#ffffff" |> typr_as_Character())
}) |> typr_as_Generic()


circle$Circle <- Circle
circle$new_circle.character <- new_circle.character
registerS3method("new_circle", "character", new_circle.character)
})
circle$new_circle <- new_circle
new_circle.character <- circle$new_circle.character