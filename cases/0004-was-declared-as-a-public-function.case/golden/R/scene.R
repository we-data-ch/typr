#' @include std.R
#' @include generic_functions.R
#' @include types.R
#' @include color.R
#' @include object.R
add <- function(x, ...) UseMethod("add")
scene <- new.env(parent = emptyenv())
local({
Object <- object$Object
Color <- color$Color
Scene <- function(background, fps, height, objects, width, .spread = NULL) {
  explicit <- list()
  if (!missing(background)) explicit[["background"]] <- background
  if (!missing(fps)) explicit[["fps"]] <- fps
  if (!missing(height)) explicit[["height"]] <- height
  if (!missing(objects)) explicit[["objects"]] <- objects
  if (!missing(width)) explicit[["width"]] <- width
  x <- typr_spread_record(explicit, .spread)
  typr_as_Scene(x)
}
typr_as_Scene <- function(x) {
  if (!inherits(x, "Scene")) class(x) <- c("Scene", "list")
  x <- validate_Scene(x)
  x <- validate(x)
  x
}
as.Scene <- typr_as_Scene
validate_Scene <- function(x) {
  required_fields <- c("background", "fps", "height", "objects", "width")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Scene: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Scene", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["background"]], "character")) typr_fail("Scene", "background", "wrong_class", "character", class(x[["background"]])[1], "Validation failed for type Scene: field 'background' must be of class character")
  if (anyNA(x[["background"]])) typr_fail("Scene", "background", "na", "character", "NA", "Validation failed for type Scene: field 'background' must not contain NA")
  if (!inherits(x[["fps"]], "integer")) typr_fail("Scene", "fps", "wrong_class", "integer", class(x[["fps"]])[1], "Validation failed for type Scene: field 'fps' must be of class integer")
  if (anyNA(x[["fps"]])) typr_fail("Scene", "fps", "na", "integer", "NA", "Validation failed for type Scene: field 'fps' must not contain NA")
  if (!inherits(x[["height"]], "integer")) typr_fail("Scene", "height", "wrong_class", "integer", class(x[["height"]])[1], "Validation failed for type Scene: field 'height' must be of class integer")
  if (anyNA(x[["height"]])) typr_fail("Scene", "height", "na", "integer", "NA", "Validation failed for type Scene: field 'height' must not contain NA")
  for (v1 in typr_elements(x[["objects"]])) {
    typr_check_fields(v1, c("fill", "position", "radius", "stroke"), "Validation failed for type Scene: field 'objects'")
    if (!inherits(v1[["fill"]], "character")) typr_fail("Scene", "objects$fill", "wrong_class", "character", class(v1[["fill"]])[1], "Validation failed for type Scene: field 'objects$fill' must be of class character")
    if (anyNA(v1[["fill"]])) typr_fail("Scene", "objects$fill", "na", "character", "NA", "Validation failed for type Scene: field 'objects$fill' must not contain NA")
    typr_check_refinement("Scene", "objects$position", "length(2)", "Validation failed for type Scene: field 'objects$position'", typr_refine_length(typr_unwrap(v1[["position"]]), 2L, "validate_Scene"), v1[["position"]])
    v2 <- typr_atomic(v1[["position"]])
    if (length(v2) > 0) {
      if (!(is.integer(v2) || (is.numeric(v2) && all(v2 == trunc(v2), na.rm = TRUE)))) typr_fail("Scene", "objects$position", "wrong_class", "integer", class(v2)[1], "Validation failed for type Scene: field 'objects$position' must be of class integer")
      if (anyNA(v2)) typr_fail("Scene", "objects$position", "na", "integer", "NA", "Validation failed for type Scene: field 'objects$position' must not contain NA")
    }
    if (!inherits(v1[["radius"]], "integer")) typr_fail("Scene", "objects$radius", "wrong_class", "integer", class(v1[["radius"]])[1], "Validation failed for type Scene: field 'objects$radius' must be of class integer")
    if (anyNA(v1[["radius"]])) typr_fail("Scene", "objects$radius", "na", "integer", "NA", "Validation failed for type Scene: field 'objects$radius' must not contain NA")
    if (!inherits(v1[["stroke"]], "character")) typr_fail("Scene", "objects$stroke", "wrong_class", "character", class(v1[["stroke"]])[1], "Validation failed for type Scene: field 'objects$stroke' must be of class character")
    if (anyNA(v1[["stroke"]])) typr_fail("Scene", "objects$stroke", "na", "character", "NA", "Validation failed for type Scene: field 'objects$stroke' must not contain NA")
  }
  if (!inherits(x[["width"]], "integer")) typr_fail("Scene", "width", "wrong_class", "integer", class(x[["width"]])[1], "Validation failed for type Scene: field 'width' must be of class integer")
  if (anyNA(x[["width"]])) typr_fail("Scene", "width", "na", "integer", "NA", "Validation failed for type Scene: field 'width' must not contain NA")
  x
}

`new_scene` <- (function() {
Scene(width = 1920L |> typr_as_Integer(), height = 1080L |> typr_as_Integer(), background = "#000000" |> typr_as_Character(), fps = 60L |> typr_as_Integer(), objects = typed_vec(dim = c(0)) |> typr_as_Array0())
}) |> typr_as_Generic()

#' @method add Scene
`add.Scene` <- (function(self, obj) {
Scene(objects = extend(self$objects, obj), .spread = self)
}) |> typr_as_Generic()

scene$Scene <- Scene
scene$new_scene <- new_scene
scene$add.Scene <- add.Scene
registerS3method("add", "Scene", add.Scene)
})
scene$add <- add
add.Scene <- scene$add.Scene