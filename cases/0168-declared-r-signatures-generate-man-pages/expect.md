# declared-r-signatures-generate-man-pages

## Ce qui DEVRAIT se passer

Les déclarations d'interop R ne devraient pas produire de documentation. Les noms entre backticks (`` `is.null`.Rd ``) donnent aussi des fichiers invalides pour R CMD build.

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
