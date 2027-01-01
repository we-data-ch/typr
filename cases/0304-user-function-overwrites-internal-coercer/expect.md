# user-function-overwrites-internal-coercer

## Ce qui DEVRAIT se passer

`fr$x` doit valoir `41`.

Aujourd'hui `let as <- fn(a: Frame)` est émise sous le nom `as.Frame`, qui est aussi le coerceur interne appelé par le constructeur `Frame`. `Frame:{ x: 41 }` vaut donc `2`. Les noms internes (`as.T`, `validate_T`) ne doivent pas pouvoir être pris par une méthode utilisateur.
