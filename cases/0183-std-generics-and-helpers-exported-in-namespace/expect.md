# std-generics-and-helpers-exported-in-namespace

## Ce qui DEVRAIT se passer

Un package runtime ne devrait exporter que ses `@pub`. Ici ~139 noms sont exportés, dont `print` et `expect_false` qui masquent base R / testthat (c'est la raison de la décision 0002 de typrtools).

Trouvé en portant `typrtools` en TypR pur (typr 0.7.1).
