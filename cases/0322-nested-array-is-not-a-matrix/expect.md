# nested-array-is-not-a-matrix

## Ce qui DEVRAIT se passer

`[[1, 2, 3], [4, 5, 6]]` est un `[2, [3, int]]`, et `nrow`, `ncol` et `t` acceptent ce type. `nrow` doit rendre 2, `ncol` 3, et `t` un tableau non vide.

Aujourd'hui la valeur est un `typed_vec` sans `dim` R : on obtient `NULL`, `NULL` et `typed_vec(0)`. Voir aussi 0279 et `rfcs/0044-nested-arrays.md`.
