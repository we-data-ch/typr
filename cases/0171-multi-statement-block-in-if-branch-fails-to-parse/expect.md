# multi-statement-block-in-if-branch-fails-to-parse

## Ce qui DEVRAIT se passer

`if (c) { let k <- 2; k } else { 1 }` est refusé ("You forgot a semicolon").

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
