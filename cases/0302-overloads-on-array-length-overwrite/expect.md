# overloads-on-array-length-overwrite

## Ce qui DEVRAIT se passer

`size_of([1, 2])` doit afficher `got two`. Refuser la paire à la compilation serait aussi acceptable.

Aujourd'hui `[2, int]` et `[3, int]` donnent tous deux `size_of.integer`, et la dernière définition répond aux deux appels.
