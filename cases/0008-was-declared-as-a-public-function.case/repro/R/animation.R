#' @include std.R
#' @include generic_functions.R
#' @include types.R
new_animation <- function(x, ...) UseMethod("new_animation")
set_time <- function(x, ...) UseMethod("set_time")
animation <- new.env(parent = emptyenv())
local({
# Data to store what animation to apply
Animation <- function(duration, from, target, time, to, .spread = NULL) {
  explicit <- list()
  if (!missing(duration)) explicit[["duration"]] <- duration
  if (!missing(from)) explicit[["from"]] <- from
  if (!missing(target)) explicit[["target"]] <- target
  if (!missing(time)) explicit[["time"]] <- time
  if (!missing(to)) explicit[["to"]] <- to
  x <- typr_spread_record(explicit, .spread)
  as.Animation(x)
}
as.Animation <- function(x) {
  if (!inherits(x, "Animation")) class(x) <- c("Animation", "list")
  x <- validate_Animation(x)
  x <- validate(x)
  x
}
validate_Animation <- function(x) {
  required_fields <- c("duration", "from", "target", "time", "to")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    stop(paste0("Validation failed for type Animation: missing fields: ", paste(missing_fields, collapse = ", ")))
  }
  if (!inherits(x[["duration"]], "integer")) stop("Validation failed for type Animation: field 'duration' must be of class integer")
  if (anyNA(x[["duration"]])) stop("Validation failed for type Animation: field 'duration' must not contain NA")
  if (!inherits(x[["target"]], "character")) stop("Validation failed for type Animation: field 'target' must be of class character")
  if (anyNA(x[["target"]])) stop("Validation failed for type Animation: field 'target' must not contain NA")
  if (!inherits(x[["time"]], "integer")) stop("Validation failed for type Animation: field 'time' must be of class integer")
  if (anyNA(x[["time"]])) stop("Validation failed for type Animation: field 'time' must not contain NA")
  x
}
#' @method new_animation character
`new_animation.character` <- (function(id, from, to, duration) {
Animation(target = id, from = from, to = to, duration = duration, time = 0L |> as.Integer())
}) |> as.Generic()

#' @method set_time Animation
`set_time.Animation` <- (function(self, time) {
Animation(time = time, .spread = self)
}) |> as.Generic()

animation$Animation <- Animation
animation$new_animation.character <- new_animation.character
registerS3method("new_animation", "character", new_animation.character)
animation$set_time.Animation <- set_time.Animation
registerS3method("set_time", "Animation", set_time.Animation)
})
animation$new_animation <- new_animation
new_animation.character <- animation$new_animation.character
animation$set_time <- set_time
set_time.Animation <- animation$set_time.Animation