# overloads-on-scalar-and-vector-overwrite

## Ce qui DEVRAIT se passer

`kind(1)` doit afficher `got scalar`. Refuser la paire à la compilation serait aussi acceptable.

Aujourd'hui les deux définitions s'appellent `kind.integer` : en R, un scalaire et un vecteur ont la même classe implicite. Lié au point 1 de « Ce qui reste fragile » dans `theory/croisements.md`.
