# call-array-of-functions

## Ce qui DEVRAIT se passer

`rfcs/0000-call-array-of-functions.md` : si `fs` est un tableau de fonctions de même signature,
`fs(10)` appelle chaque fonction avec `10` et renvoie le tableau des résultats, dans l'ordre.

Le R émis passe par `typr_call_each` (`std.R`), qui évalue les arguments une seule fois.

## Localisation

`apply_function_array` (`crates/typr-core/src/processes/type_checking/function_application.rs`) et
`to_r_function_app` (`crates/typr-core/src/processes/transpiling/mod.rs`).
