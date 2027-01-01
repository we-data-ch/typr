# anonymous-record-misses-named-record-method

## Ce qui DEVRAIT se passer

Le typage accepte `list(name = …)` là où `Named` est attendu. Les deux appels doivent donc afficher `al` puis `bo`, y compris quand le record anonyme vient d'un champ.

Aujourd'hui la valeur a la classe `c('list', 'Generic', 'Any')`, et seule `hello.Named` existe.
