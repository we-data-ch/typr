# overloads-on-transparent-aliases-overwrite

## Ce qui DEVRAIT se passer

Un alias est toujours transparent (décision « A type alias is always transparent ») : `Meters` et `Seconds` sont le même type `num`. Les deux définitions de `unit_of` ont donc la même signature, et `typr` doit refuser la seconde.

Aujourd'hui les deux sont émises sous le nom `unit_of.numeric`. La dernière gagne, et `unit_of(dist)` affiche `unit-seconds` alors que `typr check` réussit.

Pour distinguer les deux types, l'utilisateur doit passer par `opaque`.
