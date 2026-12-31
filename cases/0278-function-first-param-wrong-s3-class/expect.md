# function-first-param-wrong-s3-class

## Ce qui DEVRAIT se passer

`app(f1, 10)`, avec `app: ((int) -> int, int) -> int`, doit s'exécuter et afficher `11`.

Aujourd'hui le code passe le typage, mais la méthode est émise sous le nom `app.integer`. `UseMethod`
la cherche d'après la classe de `f1` (`function`, `Function1`, `Any`) et ne la trouve pas.

Le suffixe est la classe du premier paramètre *du callback*, pas celle du premier paramètre de
`app` : avec `f: (char) -> bool`, la méthode devient `app.character`.

La forme liftée échoue pareil : `[f1, f2].app(10)`.

## Localisation

Piste, non confirmée : `Var::set_type` (`crates/typr-core/src/components/language/var.rs`) et
`Context::add_arg_types` (`crates/typr-core/src/components/context/mod.rs`) remplacent un type
fonction par le type de son premier paramètre. C'est voulu pour la signature complète de `app`, mais
faux si le type reçu est déjà celui du premier paramètre, quand ce paramètre est une fonction.
