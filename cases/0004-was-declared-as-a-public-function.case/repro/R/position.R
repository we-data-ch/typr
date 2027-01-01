#' @include std.R
#' @include generic_functions.R
#' @include types.R
move <- function(x, ...) UseMethod("move")
position <- new.env(parent = emptyenv())
local({
Position <- function(position, .spread = NULL) {
  explicit <- list()
  if (!missing(position)) explicit[["position"]] <- position
  x <- typr_spread_record(explicit, .spread)
  as.Position(x)
}
as.Position <- function(x) {
  if (!inherits(x, "Position")) class(x) <- c("Position", "list")
  x <- validate_Position(x)
  x <- validate(x)
  x
}
validate_Position <- function(x) {
  required_fields <- c("position")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    stop(paste0("Validation failed for type Position: missing fields: ", paste(missing_fields, collapse = ", ")))
  }
  typr_check_refinement("Validation failed for type Position: field 'position'", typr_refine_length(typr_unwrap(x[["position"]]), 2L, "validate_Position"))
  v1 <- typr_atomic(x[["position"]])
  if (length(v1) > 0) {
    if (!(is.integer(v1) || (is.numeric(v1) && all(v1 == trunc(v1), na.rm = TRUE)))) stop("Validation failed for type Position: field 'position' must be of class integer")
    if (anyNA(v1)) stop("Validation failed for type Position: field 'position' must not contain NA")
  }
  x
}
#' @method move Position
`move.Position` <- (function(self, direction) {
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
position$right <- right
position$left <- left
position$up <- up
position$down <- down
})
position$move <- move
move.Position <- position$move.Position