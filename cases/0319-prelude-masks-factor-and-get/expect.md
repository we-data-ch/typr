# prelude-masks-factor-and-get

## Ce qui DEVRAIT se passer

Du R écrit dans le même package doit garder `factor(x)` sans `levels` et `get("pi")`. Le programme doit afficher `[1] 2` puis `[1] 3`.

Aujourd'hui `factor.default` exige `levels` et n'accepte qu'un scalaire, et `get.default` exige `name`. Même problème pour `version$major` et `stats::filter`.
