# any-first-param-has-no-generic

## Ce qui DEVRAIT se passer

`get_all_generic_functions` (typr-core/src/components/context/mod.rs, filtre `!var.get_type().is_any()`) écarte la fonction du stub `UseMethod`, mais `f.default` est quand même émis. Résultat : `f` n'existe pas à l'exécution.

Attendu : `ff(1)` s'exécute et affiche `1` (un scalaire boxé s'affiche nu, cas 0112). Contournement : typer le 1er paramètre `T`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
