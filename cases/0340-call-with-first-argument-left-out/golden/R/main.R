#' @include std.R
#' @include generic_functions.R
#' @include types.R

#' @method conf numeric
`conf.numeric` <- (function(
  alpha = 0.05 |> typr_as_Number(),
  label = "welch" |> typr_as_Character()
) {
  {
    label
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()

print(conf())
print(conf(0.1 |> typr_as_Number()))
print(conf(0.1 |> typr_as_Number(), "paired" |> typr_as_Character()))
#' @method conf2 numeric
`conf2.numeric` <- (function(
  alpha = 0.05 |> typr_as_Number(),
  label = "welch" |> typr_as_Character()
) {
  {
    label
  } |>
    typr_as_Character()
}) |>
  typr_as_Generic()

print(conf2(label = "student" |> typr_as_Character()))
print(conf2(0.2 |> typr_as_Number(), "student" |> typr_as_Character()))
