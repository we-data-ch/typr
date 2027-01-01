# `Point:{ x = 3, ...p }` is rejected when p is a tied Point@A

## Ce qui DEVRAIT se passer

`Point:{ x = 3, ...p }` copie `p` et remplace un champ de la borne : le résultat est toujours le
record de l'appelant, comme pour `Self:{ x = 3, ...p }` et `list(...p, x = 3)`, déjà acceptés.
Le R émis garde bien les champs en plus et la classe de `p`.

Aujourd'hui : « Cannot spread a value of type __RIGID_0 », puis T055.

## Localisation

La boucle sur `spreads` de `type_checking/constructor_call.rs` réduit le type du spread sans
regarder `interface_constraint`, contrairement à la branche `rigid_spread` de `Lang::List` dans
`type_checking/mod.rs`.
