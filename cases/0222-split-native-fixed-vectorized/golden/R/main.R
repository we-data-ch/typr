#' @include std.R
#' @include generic_functions.R
#' @include types.R

`parts` <- strsplit(
  "Jean;Marie" |> as.Character(),
  ";" |> as.Character(),
  fixed = TRUE
)[[1]] |>
  identity()

print(parts)
`names` <- c("Jean;Marie" |> as.Character(), "Luc;Paul" |> as.Character()) |>
  identity()

`all` <- lapply(names, function(.typr_x) {
  strsplit(.typr_x, ";" |> as.Character(), fixed = TRUE)[[1]]
})

print(all)
`dotted` <- strsplit(
  "a.b.c" |> as.Character(),
  "." |> as.Character(),
  fixed = TRUE
)[[1]] |>
  identity()

print(dotted)
