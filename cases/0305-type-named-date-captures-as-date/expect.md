# type-named-date-captures-as-date

## Ce qui DEVRAIT se passer

Du R écrit dans le même package doit garder `base::as.Date`, et afficher `[1] "2026-01-01"`. C'est bien le résultat si l'on retire la ligne `type Date`.

Aujourd'hui le coerceur interne du type s'appelle `as.Date` et masque celui de R : « Validation failed for type Date ». L'avertissement `r-name-lint` ne parle que de la classe S4 `Date`.
