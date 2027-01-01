# bare-array-misses-array-alias-method

## Ce qui DEVRAIT se passer

Un alias est transparent : `[5, 6]`, `rev(c1)` et le résultat du `if` sont des `Coords`. Les trois appels doivent afficher `7`.

Aujourd'hui la méthode s'appelle `sum_up.Coords`, alors que ces valeurs sont de simples vecteurs `integer`. `rev` retire même la classe d'un `Coords` annoté.
