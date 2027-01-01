# a lowercase name is not a type

`type Fab <- fab;` ou un champ `strin` doivent produire une erreur : un nom en minuscules ne désigne un type que comme préfixe de module (`geo$Meters`). Corrigé dans `collect_undefined_aliases` (`type_checking/let_expression.rs`).
