#' @include std.R
#' @include generic_functions.R
#' @include types.R

PatientId <- function(x) {
  validate_PatientId(x)
}
validate_PatientId <- function(x) {
  if (!is.integer(x)) {
    typr_fail(
      "PatientId",
      "",
      "wrong_class",
      "integer",
      class(x)[1],
      "Validation failed for type PatientId: expected int"
    )
  }
  x
}
#' @method show PatientId
`show.PatientId` <- (function(pid) {
  {
    "pid" |> typr_as_Character()
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()

`pid` <- validate_PatientId(42L |> typr_as_Integer()) |> typr_as_PatientId()

print(show(pid))
