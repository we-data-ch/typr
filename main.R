source('std.R', echo = FALSE)
source('generic_functions.R')
source('types.R')

`f1.integer` <- (function(x) {
  {
    x + 1L |> as.Integer()
  } |>
    as.Integer()
}) |>
  as.Function1()

`app.Function1` <- (function(f, x) {
  {
    f(x)
  } |>
    as.Integer()
}) |>
  as.Generic()

`r` <- app(f1.integer, 10L |> as.Integer())

print(r)
