# c-with-variable-argument-fails-typecheck

## Ce qui DEVRAIT se passer

`c` est traité comme constructeur de tableau et exige des littéraux homogènes, même quand `@c: (...Any) -> Any` est déclaré.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
