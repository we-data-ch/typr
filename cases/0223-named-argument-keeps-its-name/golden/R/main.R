#' @include std.R
#' @include generic_functions.R
#' @include types.R

print(paste(
  rev(strsplit(
    "The greatest victory is that which requires no battle" |> as.Character(),
    " " |> as.Character(),
    fixed = TRUE
  )[[1]]),
  collapse = " " |> as.Character()
))
`joined` <- paste(
  "a" |> as.Character(),
  "b" |> as.Character(),
  sep = "-" |> as.Character()
)

print(joined)
# Declared parameter names that R does not know stay positional.
print(startsWith("abc" |> as.Character(), "ab" |> as.Character()))
print(strsplit("c d" |> as.Character(), " " |> as.Character(), fixed = TRUE)[[
  1
]])
# A TypR function goes through a `function(x, ...)` stub.
#' @method glue integer
`glue.integer` <- (function(p, x) {
  {
    paste(p, x, sep = "_" |> as.Character())
  } |>
    as.Character()
}) |>
  as.Generic()

print(glue(1L |> as.Integer(), "y" |> as.Character()))
