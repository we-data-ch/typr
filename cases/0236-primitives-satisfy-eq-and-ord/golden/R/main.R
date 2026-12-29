#' @include std.R
#' @include generic_functions.R
#' @include types.R

print(sort(
  c(3L |> as.Integer(), 1L |> as.Integer(), 2L |> as.Integer()) |> identity()
))
print(unique(
  c(2.5 |> as.Number(), 2.5 |> as.Number(), 1.5 |> as.Number()) |> identity()
))
print(sort(
  c("pear" |> as.Character(), "apple" |> as.Character()) |> identity()
))
print("primitives sorted" |> as.Character())
