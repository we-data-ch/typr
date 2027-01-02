# some-in-option-field-is-not-an-option

## Ce qui DEVRAIT se passer

`n2$nxt.unwrap()` doit afficher `42`.

Aujourd'hui le tag reçoit la classe générée `Union1` au lieu de `Option`, et `unwrap.Option` est introuvable. Proche de 0280.
