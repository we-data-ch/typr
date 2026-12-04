# parse-error-location-points-at-fn

## Ce qui DEVRAIT se passer

Le vrai problème est ligne 3 (`let z <- ;`, valeur manquante ; le repro d'origine, un `let` dans une branche `if`, parse depuis 0171), l'erreur est rapportée ligne 1 sur `fn(`.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
