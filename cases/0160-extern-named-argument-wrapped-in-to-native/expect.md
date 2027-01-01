# extern-named-argument-wrapped-in-to-native

## Ce qui DEVRAIT se passer

Le nom d'argument est avalé dans l'appel de frontière : `to_native(envir = env)` au lieu de `envir = erase(to_native(env))`. À l'exécution : `argument "x" is missing`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
