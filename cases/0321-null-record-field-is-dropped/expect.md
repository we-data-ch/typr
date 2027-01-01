# null-record-field-is-dropped

## Ce qui DEVRAIT se passer

`Box:{ v: null, w: 42 }` est bien typé : le programme doit afficher `42`.

Aujourd'hui le constructeur fait `explicit[["v"]] <- v`. En R, affecter `NULL` supprime l'élément, et `validate_Box` déclare `v` manquant. Il faut `explicit["v"] <- list(v)`.
