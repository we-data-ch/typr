# lift-array-parameters-rejected

RFC : `rfcs/0000-lift-array-parameters.md`.

## Ce qui DEVRAIT se passer

Le lifting retire un seul niveau. Un tableau plus profond, une ligne d'une autre longueur que celle du
paramètre, ou deux arguments parcourus de longueurs différentes sont refusés (T042). L'aide dit ce qu'une
étape recevrait, ou quelles longueurs diffèrent.
