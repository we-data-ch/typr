# nested-array-literal-loses-rows

## Ce qui DEVRAIT se passer

`[[3, 4], [5, 6]]` a le type `[2, [2, int]]` : deux éléments, qui sont des lignes. `m[1]` vaut donc
`3 4`, `length(m)` vaut 2, et `map`, `extend` et `filter` parcourent les lignes. Le résultat est le même
que pour `[a, b]`, où `a` et `b` sont des variables. Cela vaut aussi pour trois niveaux et pour les
tableaux d'enregistrements.

## Ce qui se passait

Le littéral était aplati (`typed_vec(3L, 4L, 5L, 6L, dim = c(2, 2))`). `let x: [2, int] <- m[1]` était
accepté, mais `x` valait `3`. Un alias `[2, [2, int]]` refusait son propre littéral (« expected length 2,
got 4 »). Des lignes composées étaient aussi fusionnées par `typed_vec()`, même données par des variables.

## Où

- `array_literal_raw` (`crates/typr-core/src/processes/transpiling/mod.rs`) : une entrée par élément.
- `typr_holds_rows` et `typr_cells` (`crates/typr-cli/configs/src/std.R`) : garder les lignes, et retrouver
  les cellules pour `print` et `sum`.
