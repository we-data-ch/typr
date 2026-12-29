#' @include std.R
#' @include generic_functions.R
#' @include types.R

Personne <- function(age, nom, .spread = NULL) {
  explicit <- list()
  if (!missing(age)) {
    explicit[["age"]] <- age
  }
  if (!missing(nom)) {
    explicit[["nom"]] <- nom
  }
  x <- typr_spread_record(explicit, .spread)
  as.Personne(x)
}
as.Personne <- function(x) {
  if (!inherits(x, "Personne")) {
    class(x) <- c("Personne", "Chat", "Record0", "list")
  }
  x <- validate_Personne(x)
  x <- typr_validate(x)
  x
}
validate_Personne <- function(x) {
  required_fields <- c("age", "nom")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Personne: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Personne", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["age"]], "integer")) {
    typr_fail(
      "Personne",
      "age",
      "wrong_class",
      "integer",
      class(x[["age"]])[1],
      "Validation failed for type Personne: field 'age' must be of class integer"
    )
  }
  if (anyNA(x[["age"]])) {
    typr_fail(
      "Personne",
      "age",
      "na",
      "integer",
      "NA",
      "Validation failed for type Personne: field 'age' must not contain NA"
    )
  }
  if (!inherits(x[["nom"]], "character")) {
    typr_fail(
      "Personne",
      "nom",
      "wrong_class",
      "character",
      class(x[["nom"]])[1],
      "Validation failed for type Personne: field 'nom' must be of class character"
    )
  }
  if (anyNA(x[["nom"]])) {
    typr_fail(
      "Personne",
      "nom",
      "na",
      "character",
      "NA",
      "Validation failed for type Personne: field 'nom' must not contain NA"
    )
  }
  x
}

#' @method annee_prochaine Personne
`annee_prochaine.Personne` <- (function(self) {
  self$age <- self[["age", exact = TRUE]] + 1L |> as.Integer()
  self
}) |>
  as.Generic()

#' @method annees_suivantes Personne
`annees_suivantes.Personne` <- (function(self, annees) {
  self$age <- self[["age", exact = TRUE]] + annees
  self
}) |>
  as.Generic()

#' @method nom_de Personne
`nom_de.Personne` <- (function(self) {
  {
    self[["nom", exact = TRUE]]
  } |>
    as.Character()
}) |>
  as.Generic()


`jean` <- state(Personne(
  nom = "Jean" |> as.Character(),
  age = 25L |> as.Integer()
))

update(
  jean,
  (function(typr_state_value) annee_prochaine(typr_state_value)) |> as.Generic()
)
update(
  jean,
  (function(typr_state_value) {
    annees_suivantes(typr_state_value, annees = 5L |> as.Integer())
  }) |>
    as.Generic()
)
update(
  jean,
  (function(typr_state_value) {
    annees_suivantes(typr_state_value, 2L |> as.Integer())
  }) |>
    as.Generic()
)
update(
  jean,
  (function(typr_state_value) annee_prochaine(typr_state_value)) |> as.Generic()
)
#' @method vieillir State
`vieillir.State` <- (function(s) {
  {
    update(
      s,
      (function(typr_state_value) annee_prochaine(typr_state_value)) |>
        as.Generic()
    )
    update(
      s,
      (function(typr_state_value) {
        annees_suivantes(typr_state_value, get(jean)[["age", exact = TRUE]])
      }) |>
        as.Generic()
    )
  } |>
    as.Empty0()
}) |>
  as.Generic()

vieillir(jean)
for (i in c(1L |> as.Integer(), 2L |> as.Integer()) |> identity()) {
  {
    update(
      jean,
      (function(typr_state_value) annee_prochaine(typr_state_value)) |>
        as.Generic()
    )
  }
}
if (TRUE |> as.Boolean()) {
  {
    update(
      jean,
      (function(typr_state_value) annee_prochaine(typr_state_value)) |>
        as.Generic()
    )
  }
}
`snapshot` <- get(jean)

`p` <- annee_prochaine(get(jean))

print(snapshot[["age", exact = TRUE]])
print(p[["age", exact = TRUE]])
print(version(jean))
grandir <- function(x, ...) UseMethod("grandir")
essai <- function(x, ...) UseMethod("essai")
M <- new.env(parent = emptyenv())
local({
  Chat <- function(age, .spread = NULL) {
    explicit <- list()
    if (!missing(age)) {
      explicit[["age"]] <- age
    }
    x <- typr_spread_record(explicit, .spread)
    as.Chat(x)
  }
  as.Chat <- function(x) {
    if (!inherits(x, "Chat")) {
      class(x) <- c("Chat", "list")
    }
    x <- validate_Chat(x)
    x <- typr_validate(x)
    x
  }
  validate_Chat <- function(x) {
    required_fields <- c("age")
    missing_fields <- setdiff(required_fields, names(x))
    if (length(missing_fields) > 0) {
      missing <- missing_fields[[1]]
      message <- paste0(
        "Validation failed for type Chat: missing fields: ",
        paste(missing_fields, collapse = ", ")
      )
      typr_fail("Chat", missing, "missing_field", missing, "missing", message)
    }
    if (!inherits(x[["age"]], "integer")) {
      typr_fail(
        "Chat",
        "age",
        "wrong_class",
        "integer",
        class(x[["age"]])[1],
        "Validation failed for type Chat: field 'age' must be of class integer"
      )
    }
    if (anyNA(x[["age"]])) {
      typr_fail(
        "Chat",
        "age",
        "na",
        "integer",
        "NA",
        "Validation failed for type Chat: field 'age' must not contain NA"
      )
    }
    x
  }

  #' @param self \code{Chat}
  #' @return \code{Chat}
  #' @export
  #' @method grandir Chat
  `grandir.Chat` <- (function(self) {
    self$age <- self[["age", exact = TRUE]] + 1L |> as.Integer()
    self
  }) |>
    as.Generic()

  #' @param n \code{int}
  #' @return \code{int}
  #' @export
  #' @method essai integer
  `essai.integer` <- (function(n) {
    {
      `c` <- state(Chat(age = n))

      update(
        c,
        (function(typr_state_value) grandir(typr_state_value)) |> as.Generic()
      )
      get(c)$age
    } |>
      as.Integer()
  }) |>
    as.Function82()

  M$Chat <- Chat
  M$grandir.Chat <- grandir.Chat
  registerS3method("grandir", "Chat", grandir.Chat)
  M$essai.integer <- essai.integer
  registerS3method("essai", "integer", essai.integer)
})
M$grandir <- grandir
grandir.Chat <- M$grandir.Chat
M$essai <- essai
essai.integer <- M$essai.integer
print(M$essai(3L |> as.Integer()))
#' @method boucle integer
`boucle.integer` <- (function(n) {
  {
    `c` <- state(Personne(nom = "x" |> as.Character(), age = n))

    for (i in c(1L |> as.Integer(), 2L |> as.Integer()) |> identity()) {
      {
        update(
          c,
          (function(typr_state_value) annee_prochaine(typr_state_value)) |>
            as.Generic()
        )
      }
    }
    `f` <- (function(x) {
      {
        update(
          c,
          (function(typr_state_value) annees_suivantes(typr_state_value, x)) |>
            as.Generic()
        )
        x
      } |>
        as.Integer()
    }) |>
      as.Function82()

    f(5L |> as.Integer())
    get(c)$age
  } |>
    as.Integer()
}) |>
  as.Function82()

print(boucle(0L |> as.Integer()))
