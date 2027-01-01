# nested-array-literal-is-flattened

## Ce qui DEVRAIT se passer

`[[1, 2], [3, 4]]` est typé `[2, [2, int]]`. `map` doit donc recevoir 2 lignes et afficher `3 7`.

Aujourd'hui le littéral est émis aplati :

```r
`a` <- typed_vec(1L, 2L, 3L, 4L, dim = c(2, 2))
```

`map` parcourt alors 4 scalaires et R s'arrête sur `v[[2]] : indice hors limites`. De même, `a[2]`
renvoie `2`, au lieu de la ligne `[3, 4]`.

Avec `u: [2, int]` et `v: [2, int]`, `[u, v]` a le même type mais émet `typed_vec(u, v, dim = c(2, 2))`.
Ses éléments sont bien les lignes, et le même `map` affiche `3 7`. Un seul type a donc deux
représentations à l'exécution.

Lié à `rfcs/0000-nested-arrays.md`.
