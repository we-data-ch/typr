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
  as.Scene(x)
}
as.Scene <- function(x) {
  if (!inherits(x, "Scene")) class(x) <- c("Scene", "list")
  x <- validate_Scene(x)
  x <- validate(x)
  x
}
validate_Scene <- function(x) {
  required_fields <- c("background", "fps", "height", "objects", "width")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    stop(paste0("Validation failed for type Scene: missing fields: ", paste(missing_fields, collapse = ", ")))
  }
  if (!inherits(x[["background"]], "character")) stop("Validation failed for type Scene: field 'background' must be of class character")
  if (anyNA(x[["background"]])) stop("Validation failed for type Scene: field 'background' must not contain NA")
  if (!inherits(x[["fps"]], "integer")) stop("Validation failed for type Scene: field 'fps' must be of class integer")
  if (anyNA(x[["fps"]])) stop("Validation failed for type Scene: field 'fps' must not contain NA")
  if (!inherits(x[["height"]], "integer")) stop("Validation failed for type Scene: field 'height' must be of class integer")
  if (anyNA(x[["height"]])) stop("Validation failed for type Scene: field 'height' must not contain NA")
  for (v1 in typr_elements(x[["objects"]])) {
    typr_check_fields(v1, c("fill", "position", "radius", "stroke"), "Validation failed for type Scene: field 'objects'")
    if (!inherits(v1[["fill"]], "character")) stop("Validation failed for type Scene: field 'objects$fill' must be of class character")
    if (anyNA(v1[["fill"]])) stop("Validation failed for type Scene: field 'objects$fill' must not contain NA")
    typr_check_refinement("Validation failed for type Scene: field 'objects$position'", typr_refine_length(typr_unwrap(v1[["position"]]), 2L, "validate_Scene"))
    v2 <- typr_atomic(v1[["position"]])
    if (length(v2) > 0) {
      if (!(is.integer(v2) || (is.numeric(v2) && all(v2 == trunc(v2), na.rm = TRUE)))) stop("Validation failed for type Scene: field 'objects$position' must be of class integer")
      if (anyNA(v2)) stop("Validation failed for type Scene: field 'objects$position' must not contain NA")
    }
    if (!inherits(v1[["radius"]], "integer")) stop("Validation failed for type Scene: field 'objects$radius' must be of class integer")
    if (anyNA(v1[["radius"]])) stop("Validation failed for type Scene: field 'objects$radius' must not contain NA")
    if (!inherits(v1[["stroke"]], "character")) stop("Validation failed for type Scene: field 'objects$stroke' must be of class character")
    if (anyNA(v1[["stroke"]])) stop("Validation failed for type Scene: field 'objects$stroke' must not contain NA")
  }
  if (!inherits(x[["width"]], "integer")) stop("Validation failed for type Scene: field 'width' must be of class integer")
  if (anyNA(x[["width"]])) stop("Validation failed for type Scene: field 'width' must not contain NA")
  x
}
`new_scene` <- (function() {
Scene(width = 1920L |> as.Integer(), height = 1080L |> as.Integer(), background = "#000000" |> as.Character(), fps = 60L |> as.Integer(), objects = typed_vec(dim = c(0)) |> as.Array0())
}) |> as.Generic()

#' @method add Scene
`add.Scene` <- (function(self, obj) {
Scene(objects = extend(self$objects, obj), .spread = self)
}) |> as.Generic()

scene$Scene <- Scene
scene$new_scene <- new_scene
scene$add.Scene <- add.Scene
registerS3method("add", "Scene", add.Scene)
})
scene$add <- add
add.Scene <- scene$add.Scene