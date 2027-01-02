# int-plus-date-loses-the-date-class

## Ce qui DEVRAIT se passer

Du R qui additionne le résultat d'une fonction TypR et une date doit afficher `[1] "2026-01-06"`, comme avec `5L`.

Aujourd'hui la valeur rendue porte la classe `Integer`, dont `Ops.Integer` entre en conflit avec `+.Date` : R ignore les deux méthodes et rend un nombre, `20459`.
