# struct-tags-environment-in-place

## Ce qui DEVRAIT se passer

Les environnements ont une sémantique de référence : `class(x) <- ...` modifie l'objet original. Après `g(e)`, `class(e)` contient `State`/`Any`/`None`.

Attendu : `[1] "environment"`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
