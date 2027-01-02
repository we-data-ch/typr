# usemethod-inside-fn

## Ce qui DEVRAIT se passer

Un corps réduit à un bloc `R { }` n'est plus passé à `identity()` : `UseMethod()`, `missing()` ou `parent.frame()` ont besoin du cadre de la fonction elle-même.

Trouvé en portant `hms` en TypR (RENDU.md, E21).
