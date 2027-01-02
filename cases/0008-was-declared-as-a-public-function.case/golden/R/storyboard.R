#' @include std.R
#' @include generic_functions.R
#' @include types.R
#' @include animation.R
#' @include object.R
new_storyboard <- function(x, ...) UseMethod("new_storyboard")
snapshots <- function(x, ...) UseMethod("snapshots")
storyboard <- new.env(parent = emptyenv())
local({
Animation <- animation$Animation
Object <- object$Object
animate <- object$animate
Snapshot <- function(objects, time, .spread = NULL) {
  explicit <- list()
  if (!missing(objects)) explicit[["objects"]] <- objects
  if (!missing(time)) explicit[["time"]] <- time
  x <- typr_spread_record(explicit, .spread)
  typr_as_Snapshot(x)
}
typr_as_Snapshot <- function(x) {
  if (!inherits(x, "Snapshot")) class(x) <- c("Snapshot", "list")
  x <- validate_Snapshot(x)
  x <- validate(x)
  x
}
as.Snapshot <- typr_as_Snapshot
validate_Snapshot <- function(x) {
  required_fields <- c("objects", "time")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type Snapshot: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("Snapshot", missing, "missing_field", missing, "missing", message)
  }
  for (v1 in typr_elements(x[["objects"]])) {
    typr_check_fields(v1, c("id"), "Validation failed for type Snapshot: field 'objects'")
    if (!inherits(v1[["id"]], "character")) typr_fail("Snapshot", "objects$id", "wrong_class", "character", class(v1[["id"]])[1], "Validation failed for type Snapshot: field 'objects$id' must be of class character")
    if (anyNA(v1[["id"]])) typr_fail("Snapshot", "objects$id", "na", "character", "NA", "Validation failed for type Snapshot: field 'objects$id' must not contain NA")
  }
  if (!inherits(x[["time"]], "integer")) typr_fail("Snapshot", "time", "wrong_class", "integer", class(x[["time"]])[1], "Validation failed for type Snapshot: field 'time' must be of class integer")
  if (anyNA(x[["time"]])) typr_fail("Snapshot", "time", "na", "integer", "NA", "Validation failed for type Snapshot: field 'time' must not contain NA")
  x
}

StoryBoard <- function(objects, snapshots, .spread = NULL) {
  explicit <- list()
  if (!missing(objects)) explicit[["objects"]] <- objects
  if (!missing(snapshots)) explicit[["snapshots"]] <- snapshots
  x <- typr_spread_record(explicit, .spread)
  typr_as_StoryBoard(x)
}
typr_as_StoryBoard <- function(x) {
  if (!inherits(x, "StoryBoard")) class(x) <- c("StoryBoard", "list")
  x <- validate_StoryBoard(x)
  x <- validate(x)
  x
}
as.StoryBoard <- typr_as_StoryBoard
validate_StoryBoard <- function(x) {
  required_fields <- c("objects", "snapshots")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0("Validation failed for type StoryBoard: missing fields: ", paste(missing_fields, collapse = ", "))
    typr_fail("StoryBoard", missing, "missing_field", missing, "missing", message)
  }
  for (v1 in typr_elements(x[["objects"]])) {
    typr_check_fields(v1, c("id"), "Validation failed for type StoryBoard: field 'objects'")
    if (!inherits(v1[["id"]], "character")) typr_fail("StoryBoard", "objects$id", "wrong_class", "character", class(v1[["id"]])[1], "Validation failed for type StoryBoard: field 'objects$id' must be of class character")
    if (anyNA(v1[["id"]])) typr_fail("StoryBoard", "objects$id", "na", "character", "NA", "Validation failed for type StoryBoard: field 'objects$id' must not contain NA")
  }
  x
}

#' @method new_storyboard Array0
`new_storyboard.Array0` <- (function(objects) {
StoryBoard(objects = objects, snapshots = typed_vec(dim = c(0)) |> typr_as_Array1())
}) |> typr_as_Generic()

#' @method snapshot StoryBoard
`snapshot.StoryBoard` <- (function(self, animation) {
`objs` <- map(self$objects, function(x) { animate(x, animation) })

`snap` <- Snapshot(time = animation$time, objects = objs)

StoryBoard(objects = objs, snapshots = extend(self$snapshots, snap))
}) |> typr_as_Generic()

#' @method snapshots StoryBoard
`snapshots.StoryBoard` <- (function(self, actions) {
fold(actions, self, function(acc, x) { snapshot(acc, x) })
}) |> typr_as_Generic()

storyboard$Snapshot <- Snapshot
storyboard$StoryBoard <- StoryBoard
storyboard$new_storyboard.Array0 <- new_storyboard.Array0
registerS3method("new_storyboard", "Array0", new_storyboard.Array0)
snapshot <- function(x, ...) UseMethod("snapshot")
registerS3method("snapshot", "StoryBoard", snapshot.StoryBoard)
storyboard$snapshots.StoryBoard <- snapshots.StoryBoard
registerS3method("snapshots", "StoryBoard", snapshots.StoryBoard)
})
storyboard$new_storyboard <- new_storyboard
new_storyboard.Array0 <- storyboard$new_storyboard.Array0
storyboard$snapshots <- snapshots
snapshots.StoryBoard <- storyboard$snapshots.StoryBoard