# null-or-na-first-argument-misses-method

## Ce qui DEVRAIT se passer

Les deux appels sont acceptés par le typage et doivent afficher `null ok` puis `na ok`.

Aujourd'hui les méthodes ont un suffixe `Union`, alors que R cherche la classe `NULL` ou `logical`.
