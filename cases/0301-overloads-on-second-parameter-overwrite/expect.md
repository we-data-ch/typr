# overloads-on-second-parameter-overwrite

## Ce qui DEVRAIT se passer

`join2(1, 2)` doit afficher `got int` et `join2(1, "x")` `got char`. Refuser la paire à la compilation serait aussi acceptable : l'oracle interdit seulement le mauvais résultat silencieux.

Aujourd'hui le nom R ne dépend que du premier paramètre (`join2.integer` deux fois) : la dernière définition répond aux deux appels.
