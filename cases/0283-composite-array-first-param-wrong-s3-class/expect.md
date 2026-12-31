# composite-array-first-param-wrong-s3-class

## Ce qui DEVRAIT se passer

`shifted(ps, 5)` doit afficher `6 8`.

Aujourd'hui le code passe le typage, puis R s'arrête :

```
pas de méthode pour 'shifted' applicable pour un objet de classe "c('typed_vec', 'Array0', 'Array1', 'Any')"
```

La méthode est émise sous `shifted.Array2` (`[#N, Point]`), alors que la valeur porte `Array0` et
`Array1` (`[2, Point]`). Un tableau de fonctions en premier paramètre échoue de la même façon, avec
la longueur `#N` comme avec une longueur fixe. En deuxième position, tout fonctionne.

Trouvé en implémentant `rfcs/0000-call-array-of-functions.md`. Proche du cas 0278.
