# integer-overflow-on-vectors-gives-na

## Ce qui DEVRAIT se passer

Un `int` ne contient jamais `NA` (RFC-0032, cas 0110) : le dépassement doit être une erreur, comme pour un scalaire.

Aujourd'hui le contrôle est dans `Ops.Integer`, qui n'est appelé que pour une valeur de classe `Integer`. Un tableau de primitifs est un vecteur R nu, donc `[2147483647, 1] + [1, 1]` rend `NA 2`.
