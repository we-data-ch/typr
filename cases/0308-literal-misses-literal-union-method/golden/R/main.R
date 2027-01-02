#' @include std.R
#' @include generic_functions.R
#' @include types.R

validate_Color <- function(x) {
  if (!inherits(x, "character")) {
    typr_fail(
      "Color",
      "",
      "wrong_class",
      "character",
      class(x)[1],
      "Validation failed for type Color: value must be of class character"
    )
  }
  if (anyNA(x)) {
    typr_fail(
      "Color",
      "",
      "na",
      "character",
      "NA",
      "Validation failed for type Color: value must not contain NA"
    )
  }
  typr_check_enum(
    "Color",
    "",
    x,
    c("green", "red"),
    "Validation failed for type Color: value"
  )
  x
}

#' @method desc character
`desc.character` <- (function(a) {
  {
    a
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()

print(paste0(
  "color=" |> typr_as_Character(),
  desc("green" |> typr_as_Character())
))
