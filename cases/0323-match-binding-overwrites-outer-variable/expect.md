# match-binding-overwrites-outer-variable

## Ce qui DEVRAIT se passer

`radius` doit rester `outer radius` après le `match` : la liaison d'un motif est locale à sa branche.

Aujourd'hui le `match` est émis sans portée propre (`radius <- match_val__[["body"]]`), donc la variable extérieure devient un nombre alors que le vérificateur la croit toujours `char`.
