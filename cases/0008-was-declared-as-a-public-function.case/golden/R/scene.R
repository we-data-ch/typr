#' @include std.R
#' @include generic_functions.R
#' @include types.R
#' @include color.R
#' @include object.R
#' @include animation.R
#' @include storyboard.R
add <- function(x, ...) UseMethod("add")
set_objects <- function(x, ...) UseMethod("set_objects")
render <- function(x, ...) UseMethod("render")
scene <- new.env(parent = emptyenv())
local({
#' @importFrom jsonlite toJSON

Object <- object$Object
Color <- color$Color
Animation <- animation$Animation
set_time <- animation$set_time
new_storyboard <- storyboard$new_storyboard
snapshots <- storyboard$snapshots
Scene <- function(animations, background, fps, height, objects, time, width, .spread = NULL) {
  explicit <- list()
  if (!missing(animations)) explicit[["animations"]] <- animations
  if (!missing(background)) explicit[["background"]] <- background
  if (!missing(fps)) explicit[["fps"]] <- fps
  if (!missing(height)) explicit[["height"]] <- height
  if (!missing(objects)) explicit[["objects"]] <- objects
  if (!missing(time)) explicit[["time"]] <- time
  if (!missing(width)) explicit[["width"]] <- width
  x <- typr_spread_record(explicit, .spread)
  typr_as_Scene(x)
}
typr_as_Scene <- function(x) {
  if (!inherits(x, "Scene")) class(x) <- c("Scene", "Snapshot", "list")
  x <- validate_Scene(x)
  x <- validate(x)
  x
}
as.Scene <- typr_as_Scene
validate_Scene <- function(x) {
  required_fields <- c("animations", "background", "fps", "height", "objects", "time", "width")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Scene: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Scene", missing, "missing_field", missing, "missing", message)
  }
  for (v1 in typr_elements(x[["animations"]])) {
    typr_check_fields(v1, c("duration", "from", "target", "time", "to"), "Validation failed for type Scene: field 'animations'")
    if (!inherits(v1[["duration"]], "integer")) typr_fail("Scene", "animations$duration", "wrong_class", "integer", class(v1[["duration"]])[1], "Validation failed for type Scene: field 'animations$duration' must be of class integer")
    if (anyNA(v1[["duration"]])) typr_fail("Scene", "animations$duration", "na", "integer", "NA", "Validation failed for type Scene: field 'animations$duration' must not contain NA")
    if (!inherits(v1[["target"]], "character")) typr_fail("Scene", "animations$target", "wrong_class", "character", class(v1[["target"]])[1], "Validation failed for type Scene: field 'animations$target' must be of class character")
    if (anyNA(v1[["target"]])) typr_fail("Scene", "animations$target", "na", "character", "NA", "Validation failed for type Scene: field 'animations$target' must not contain NA")
    if (!inherits(v1[["time"]], "integer")) typr_fail("Scene", "animations$time", "wrong_class", "integer", class(v1[["time"]])[1], "Validation failed for type Scene: field 'animations$time' must be of class integer")
    if (anyNA(v1[["time"]])) typr_fail("Scene", "animations$time", "na", "integer", "NA", "Validation failed for type Scene: field 'animations$time' must not contain NA")
  }
  if (!inherits(x[["background"]], "character")) typr_fail("Scene", "background", "wrong_class", "character", class(x[["background"]])[1], "Validation failed for type Scene: field 'background' must be of class character")
  if (anyNA(x[["background"]])) typr_fail("Scene", "background", "na", "character", "NA", "Validation failed for type Scene: field 'background' must not contain NA")
  if (!inherits(x[["fps"]], "integer")) typr_fail("Scene", "fps", "wrong_class", "integer", class(x[["fps"]])[1], "Validation failed for type Scene: field 'fps' must be of class integer")
  if (anyNA(x[["fps"]])) typr_fail("Scene", "fps", "na", "integer", "NA", "Validation failed for type Scene: field 'fps' must not contain NA")
  if (!inherits(x[["height"]], "integer")) typr_fail("Scene", "height", "wrong_class", "integer", class(x[["height"]])[1], "Validation failed for type Scene: field 'height' must be of class integer")
  if (anyNA(x[["height"]])) typr_fail("Scene", "height", "na", "integer", "NA", "Validation failed for type Scene: field 'height' must not contain NA")
  for (v2 in typr_elements(x[["objects"]])) {
    typr_check_fields(v2, c("id"), "Validation failed for type Scene: field 'objects'")
    if (!inherits(v2[["id"]], "character")) typr_fail("Scene", "objects$id", "wrong_class", "character", class(v2[["id"]])[1], "Validation failed for type Scene: field 'objects$id' must be of class character")
    if (anyNA(v2[["id"]])) typr_fail("Scene", "objects$id", "na", "character", "NA", "Validation failed for type Scene: field 'objects$id' must not contain NA")
  }
  if (!inherits(x[["time"]], "integer")) typr_fail("Scene", "time", "wrong_class", "integer", class(x[["time"]])[1], "Validation failed for type Scene: field 'time' must be of class integer")
  if (anyNA(x[["time"]])) typr_fail("Scene", "time", "na", "integer", "NA", "Validation failed for type Scene: field 'time' must not contain NA")
  if (!inherits(x[["width"]], "integer")) typr_fail("Scene", "width", "wrong_class", "integer", class(x[["width"]])[1], "Validation failed for type Scene: field 'width' must be of class integer")
  if (anyNA(x[["width"]])) typr_fail("Scene", "width", "na", "integer", "NA", "Validation failed for type Scene: field 'width' must not contain NA")
  x
}

`new_scene` <- (function() {
Scene(width = 1920L |> typr_as_Integer(), height = 1080L |> typr_as_Integer(), background = "#000000" |> typr_as_Character(), fps = 60L |> typr_as_Integer(), time = 0L |> typr_as_Integer(), objects = typed_vec(dim = c(0)) |> typr_as_Array4(), animations = typed_vec(dim = c(0)) |> typr_as_Array5())
}) |> typr_as_Generic()

#' @method add Scene
`add.Scene` <- (function(self, ani) {
`a` <- set_time(ani, self$time)

Scene(animations = {
extend(self$animations, ani)
}, time = {
a$time
}, .spread = self)
}) |> typr_as_Generic()

#' @method set_objects Scene
`set_objects.Scene` <- (function(self, objects) {
Scene(objects = objects, .spread = self)
}) |> typr_as_Generic()

#' @method render Scene
`render.Scene` <- (function(self) {
#@case: the R code says new_storyboard can't find implementation for self$objects
snapshots(new_storyboard(self$objects), self$animations)
}) |> typr_as_Generic()

scene$Scene <- Scene
scene$new_scene <- new_scene
scene$add.Scene <- add.Scene
registerS3method("add", "Scene", add.Scene)
scene$set_objects.Scene <- set_objects.Scene
registerS3method("set_objects", "Scene", set_objects.Scene)
scene$render.Scene <- render.Scene
registerS3method("render", "Scene", render.Scene)
})
scene$add <- add
add.Scene <- scene$add.Scene
scene$set_objects <- set_objects
set_objects.Scene <- scene$set_objects.Scene
scene$render <- render
render.Scene <- scene$render.Scene