# int-field-accepts-a-fraction

## Ce qui DEVRAIT se passer

`Cell:{ k: 7 / 2 }` ne doit pas créer un `int` qui vaut `3.5`. Que `/` sur des `int` rende un `num` (donc une erreur de type) ou une division entière reste à décider ; l'oracle interdit seulement `3.5` dans un champ `int`.

Aujourd'hui la division garde les attributs de son opérande, donc `3.5` porte la classe `integer`, et `validate_Cell` teste `inherits(x, "integer")` au lieu de `is.integer(x)`.
