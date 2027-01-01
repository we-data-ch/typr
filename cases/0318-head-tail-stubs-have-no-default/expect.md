# head-tail-stubs-have-no-default

## Ce qui DEVRAIT se passer

`head([1, 2, 3], 2)` doit afficher `[1] 1 2`, puis `tail` `[1] 3`.

Aujourd'hui `generic_functions.R` masque `utils::head` et `utils::tail` par un stub `UseMethod`, sans `.default`. `update` a le même défaut. Même forme que 0276 (`floor`), mais ici les signatures viennent de la bibliothèque standard.
