#' @include std.R
#' @include generic_functions.R
#' @include types.R

`c1` <- "a" |> as.Character() == "b" |> as.Character()

`c2` <- TRUE |> as.Boolean() == FALSE |> as.Boolean()

`c3` <- "a" |> as.Character() < "b" |> as.Character()

`c4` <- 1L |> as.Integer() == 2L |> as.Integer()

if (!c1 && !c2 && c3 && !c4) {
  {
    print("literals compared" |> as.Character())
  }
}
