#' @include std.R
#' @include generic_functions.R
#' @include types.R
#' @include animation.R
move <- function(x, ...) UseMethod("move")
true_move <- function(x, ...) UseMethod("true_move")
position <- new.env(parent = emptyenv())
local({
Animation <- animation$Animation
new_animation <- animation$new_animation
Position <- function(id, position, .spread = NULL) {
  explicit <- list()
  if (!missing(id)) explicit[["id"]] <- id
  if (!missing(position)) explicit[["position"]] <- position
  x <- typr_spread_record(explicit, .spread)
  as.Position(x)
}
as.Position <- function(x) {
  if (!inherits(x, "Position")) class(x) <- c("Position", "Object", "list")
  x <- validate_Position(x)
  x <- validate(x)
  x
}
validate_Position <- function(x) {
  required_fields <- c("id", "position")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    stop(paste0("Validation failed for type Position: missing fields: ", paste(missing_fields, collapse = ", ")))
  }
  if (!inherits(x[["id"]], "character")) stop("Validation failed for type Position: field 'id' must be of class character")
  if (anyNA(x[["id"]])) stop("Validation failed for type Position: field 'id' must not contain NA")
  typr_check_refinement("Validation failed for type Position: field 'position'", typr_refine_length(typr_unwrap(x[["position"]]), 2L, "validate_Position"))
  v1 <- typr_atomic(x[["position"]])
  if (length(v1) > 0) {
    if (!(is.integer(v1) || (is.numeric(v1) && all(v1 == trunc(v1), na.rm = TRUE)))) stop("Validation failed for type Position: field 'position' must be of class integer")
    if (anyNA(v1)) stop("Validation failed for type Position: field 'position' must not contain NA")
  }
  x
}
#' @method move Position
`move.Position` <- (function(self, direction, duration) {
new_animation(self$id, self$position, direction, duration)
}) |> as.Generic()

#' @method true_move Position
`true_move.Position` <- (function(self, direction, duration) {
Position(position = {
self$position + direction
}, .spread = self)
}) |> as.Generic()

`right` <- c(1L |> as.Integer(), 0L |> as.Integer())

`left` <- c(-1L |> as.Integer(), 0L |> as.Integer())

`up` <- c(0L |> as.Integer(), 1L |> as.Integer())

`down` <- c(0L |> as.Integer(), -1L |> as.Integer())

position$Position <- Position
position$move.Position <- move.Position
registerS3method("move", "Position", move.Position)
position$true_move.Position <- true_move.Position
registerS3method("true_move", "Position", true_move.Position)
position$right <- right
position$left <- left
position$up <- up
position$down <- down
})
position$move <- move
move.Position <- position$move.Position
position$true_move <- true_move
true_move.Position <- position$true_move.Position