# max-on-dates-recurses-forever

## Ce qui DEVRAIT se passer

`max` de deux dates doit rendre la plus récente, `2021-02-03`.

Aujourd'hui `max.default` appelle `base::max(erase(a))`. `erase` garde la classe `Date`, donc R redistribue sur le `max` du prélude, sans fin. C'est le piège décrit dans `std.R` pour `length.default`.
