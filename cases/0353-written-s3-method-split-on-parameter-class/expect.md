# written-s3-method-split-on-parameter-class

## Ce qui DEVRAIT se passer

Un nom écrit avec `__` est un nom de méthode complet : aucune classe ne lui est ajoutée, aucune ne doit en être retirée. roxygen2 trouve lui-même le générique `vec_cast`.

Trouvé en portant `hms` en TypR (RENDU.md, E21).
