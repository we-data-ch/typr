# floor-native-shadows-base

## Ce qui DEVRAIT se passer

`count_odd(7)` doit renvoyer `3` : `floor(7 / 2)` appelle le `floor` de base R sur le
quotient numérique et renvoie un entier.

Le code déclare lui-même la signature native `@floor: (num) -> int;`. Le transpileur
génère dans `R/generic_functions.R` un stub `floor <- function(x, ...) UseMethod('floor', x)`
qui masque `base::floor` dans le namespace du package. Aucune méthode `floor.*` n'est
définie, donc l'appel échoue à l'exécution :

```
Erreur dans UseMethod("floor", x) :
  pas de méthode pour 'floor' applicable pour un objet de classe "c('integer', 'Integer', 'Any')"
Appels : count_odd -> count_odd.integer -> as.Integer -> struct -> floor
Exécution arrêtée
```

Le R émis est syntaxiquement valide ; le défaut est sémantique : le stub généré capture
le nom `floor` et appelle `UseMethod` au lieu de la fonction réelle. Une fonction native
déclarée par l'utilisateur ne doit pas être exposée comme un générique S3 vide.

Remarque complémentaire (non couverte par ce cas) : l'argument de `floor` est coercé en
`Integer` avant l'appel (`floor(n / 2L |> as.Integer())`), ce qui tronque les valeurs
négatives avant l'arrondi. C'est un second défaut, à ouvrir séparément.