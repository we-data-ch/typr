# type-registry-overwrites-erase-tags

## Ce qui DEVRAIT se passer

`std.R` et `typr_registry.R` ne doivent pas définir le même nom. `typr_registry.R` est chargé en dernier dans un package : son `list()` remplaçait l'environnement des tags, et `erase()` ne retirait plus rien.

`typr run` ne charge pas les fichiers dans cet ordre, d'où un oracle sur le R généré.

Trouvé en portant `hms` en TypR (RENDU.md, E21).
