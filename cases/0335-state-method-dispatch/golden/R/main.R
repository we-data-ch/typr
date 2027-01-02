#' @include std.R
#' @include generic_functions.R
#' @include types.R

`make_counter` <- (function() {
  {
    state(1000L |> typr_as_Integer())
  } |>
    typr_as_State()
}) |>
  typr_as_Generic()

#' @method increment State
`increment.State` <- (function(cnt) {
  {
    update(
      cnt,
      (function(num1) {
        {
          num1 + 1L |> typr_as_Integer()
        } |>
          typr_as_Integer()
      }) |>
        typr_as_Generic()
    )
  } |>
    typr_as_Empty0()
}) |>
  typr_as_Generic()

#' @method current State
`current.State` <- (function(cnt) {
  {
    get(cnt)
  } |>
    typr_as_Integer()
}) |>
  typr_as_Generic()

`counter` <- make_counter()

increment(counter)
increment(counter)
print(current(counter))
