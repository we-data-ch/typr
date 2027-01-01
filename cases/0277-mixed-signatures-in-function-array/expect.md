# mixed-signatures-in-function-array

## Ce qui DEVRAIT se passer

`[f1, g]` avec `f1: (int) -> int` et `g: (char) -> char` doit être rejeté par le type checker,
comme l'est déjà `[1, "b"]`.

Aujourd'hui le tableau est accepté et typé `[2, fn(x: int) -> int]`, d'après son premier élément.
L'erreur n'apparaît qu'à l'exécution, quand on applique les éléments :
`fs.map(fn(f: (int) -> int): int { f(10) })` compile, puis R s'arrête sur
`pas de méthode pour 'g' applicable pour un objet de classe "c('integer', 'Integer', 'Any')"`.

Une arité différente (`(int, int) -> int`) ou un type de retour différent (`(int) -> char`) passent
de la même façon.

Les noms des paramètres ne comptent pas : `[fn(x: int): int, fn(y: int): int]` doit rester accepté.

## Localisation

`are_homogenous_types` (`crates/typr-core/src/processes/type_checking/mod.rs`) ne compare que
`to_category()`. Toutes les fonctions ont la catégorie `Function`, quelle que soit leur signature.

Même cause probable, non couverte par ce cas : `[:{a = 1}, :{b = "x"}]` est lui aussi accepté.
