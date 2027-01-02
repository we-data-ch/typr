# for-variable-overwrites-outer-variable

## Ce qui DEVRAIT se passer

Après la boucle, le vérificateur considère toujours `item` comme un `char` : le programme doit afficher `outer item`.

Aujourd'hui le `for` de R affecte dans la portée courante, et `item` vaut `2`. Même famille que le cas sur `match`.
