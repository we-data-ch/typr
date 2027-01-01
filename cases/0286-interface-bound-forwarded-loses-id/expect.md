# a bare interface parameter forwarded to the same interface loses its identity

## Ce qui DEVRAIT se passer

`g` transmet son paramètre `Lovable` à `f`, qui renvoie ce qu'on lui donne. `f(a)` a donc le type
de `a`, et `g(cat)` est un `Cat`.

Aujourd'hui, dans le corps de `g`, `f(a)` est typé par l'interface dépliée
(`interface{ love: ... }`) et non par la variable rigide : le retour est refusé.

Symptôme différent de `0285` : ici l'appel est accepté, c'est le type du résultat qui est perdu.
La cause exacte n'est pas établie ; voir la résolution d'appel dans
`type_checking/function_application.rs`.
