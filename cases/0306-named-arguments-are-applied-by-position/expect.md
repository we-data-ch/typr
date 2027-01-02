# named-arguments-are-applied-by-position

## Ce qui DEVRAIT se passer

`minus2(beta = 3, alpha = 100)` doit afficher `97`.

Aujourd'hui les noms sont perdus et l'ordre écrit est conservé : l'appel émis est `minus2(3L, 100L)`, qui affiche `-97`. Aucune erreur n'est signalée.
