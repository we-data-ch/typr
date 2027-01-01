# field-access-on-any-rejected

## Ce qui DEVRAIT se passer

`Cannot access field 'k': type any is not a record`. Pour une valeur R non typée (registre généré), `$` devrait être permis ou renvoyer `Any`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
