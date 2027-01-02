#' @include std.R
#' @include generic_functions.R
#' @include types.R

print(nchar("abcdef" |> typr_as_Character()))
print(`+`(
  sd(
    c(1 |> typr_as_Number(), 2 |> typr_as_Number(), 3 |> typr_as_Number()) |>
      identity()
  ),
  10 |> typr_as_Number()
))
print(`+`(
  var(
    c(1 |> typr_as_Number(), 2 |> typr_as_Number(), 3 |> typr_as_Number()) |>
      identity()
  ),
  20 |> typr_as_Number()
))
print(`+`(
  median(
    c(1 |> typr_as_Number(), 2 |> typr_as_Number(), 4 |> typr_as_Number()) |>
      identity()
  ),
  30 |> typr_as_Number()
))
print(`+`(
  cor(
    c(1 |> typr_as_Number(), 2 |> typr_as_Number(), 3 |> typr_as_Number()) |>
      identity(),
    c(2 |> typr_as_Number(), 4 |> typr_as_Number(), 6 |> typr_as_Number()) |>
      identity()
  ),
  40 |> typr_as_Number()
))
