# lift-array-parameters

RFC : `rfcs/0000-lift-array-parameters.md`.

## Ce qui DEVRAIT se passer

Un argument qui convient à son paramètre est passé entier à chaque étape, et sa longueur ne compte pas.
Un tableau dont les éléments conviennent est parcouru, même si le paramètre est lui-même un tableau
(`vec: [2, int]` reçoit une ligne de `[N, [2, int]]`). Le résultat a le type `[N, R]`. Un tableau imbriqué
donne le même résultat écrit en littéral ou construit avec des variables. Une longueur connue de 1
accompagne toutes les étapes.

## Ce qui se passait

`[pos, pos].move([[3, 4], [5, 6]])` et `[pos, pos, pos].move([3, 4])` étaient refusés (T042). Un `[1, int]`
à côté d'un `[3, int]` était accepté, mais échouait à l'exécution (« indice hors limites »).

## Où

- `lift_call` (`crates/typr-core/src/processes/type_checking/lifting.rs`), partagé par
  `FunctionType::lift_and_unification` et `to_r_vec_function_app`.
