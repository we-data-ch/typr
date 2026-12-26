# a named argument written with `:` names the fix

`f(annees: 5)` et `\f(annees: 5)` donnaient « Unknown element », sans dire que le `:` était en cause. Un argument nommé s'écrit avec `=` : l'erreur S027 le dit et propose `annees = ...`. Elle reste fatale. `f(a:5)` sans espace reste une plage dans un appel ordinaire.
