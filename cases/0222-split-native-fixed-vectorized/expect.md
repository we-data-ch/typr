# split-native-fixed-vectorized

## Ce qui DEVRAIT se passer

`"Jean;Marie".split(";")` est une fonction native du compilateur : elle émet
`strsplit("Jean;Marie", ";", fixed = TRUE)[[1]]` (séparateur littéral, jamais une
regex) sans définir de fonction `split` dans le R généré — `base::split` (qui
dispatch sur un facteur) reste intact.

Le résultat est vectorisable : `names.split(";")` sur `[char]` lève l'appel
élément par élément (`lapply(names, function(.typr_x) strsplit(.typr_x, ";",
fixed = TRUE)[[1]])`), avec le type inféré `[M, [#N, char]]`. Le `[[1]]` ne doit
jamais être appliqué au niveau du vecteur entier (le bug de `strsplit.default`,
qui ne renvoyait que le premier élément de la liste).

## Localisation

- `crates/typr-cli/configs/std/default.ty` : signature `@split: (s: char, sep: char) -> [#N, char];` (`#! targets: r, rust`).
- `crates/typr-core/src/processes/transpiling/mod.rs` : `to_r_split_app`, appelé depuis `to_r_function_app` et `to_r_vec_function_app`.
- `crates/typr-core/src/utils/standard_library.rs` : `split` dans `BLACKLIST` pour ne pas générer de stub `UseMethod`.
- `crates/typr-core/src/processes/rust_backend/` : intrinsèque `typr_rt::split` + levée élément par élément.

Avant le correctif, `"Jean;Marie".split(";")` échouait au typage
(`type [any, char] doesn't match type any`) et le fallback `strsplit.default`
de `std.R` (`base::strsplit(s, d, ...)[[1]]`) cassait la vectorisation.
