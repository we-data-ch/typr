# Rapport — tests TypR non découverts par `testthat`

- **Projet** : `framr`
- **Fichier concerné** : `TypR/coords.ty`
- **Version de TypR** : `typr-cli 0.6.2`
- **Version de testthat** : `3.3.2`
- **Date** : 2026-12-02

## Résumé

Le bloc `Test` de `TypR/coords.ty` est bien transpilé. Le problème n'est pas la syntaxe du test,
mais **l'emplacement du fichier généré** : `testthat` ne le découvre pas.

Le fichier existe actuellement ici :

```text
tests/testthat/test-/home/fabrice/temp1/typr/framr/coords.R
```

au lieu de :

```text
tests/testthat/test-coords.R
```

## Cause 1 — chemin de test malformé

TypR construit le nom du fichier de test à partir du chemin de la source. Avec un chemin absolu,
les séparateurs de répertoires sont conservés dans le nom :

```text
tests/testthat/test- + /home/fabrice/temp1/typr/framr/coords + .R
```

Ce qui produit l'arborescence :

```text
tests/testthat/test-/home/fabrice/temp1/typr/framr/coords.R
```

Or `testthat` ne scanne que les fichiers situés **directement** dans `tests/testthat/`, sans
récursion :

```r
dir(path, "^test.*\\.[rR]$")
```

Le dossier `test-/` ne correspond donc à aucun fichier de test : `testthat` en découvre zéro.

À noter : en `0.6.2`, les modules importés sont enregistrés en chemin absolu dans le cache
(`.typr_cache/manifest.json`), ce qui peut produire le même chemin imbriqué même sans passer
explicitement un chemin absolu à la commande.

## Cause 2 — `typr test` ne construit pas `coords.ty`

`typr test` part de `TypR/main.ty` et ne construit que les modules atteignables par les imports.
Dans ce projet, le graphe actuel est :

```text
main.ty -> scene.ty -> object.ty
```

`coords.ty` n'est pas dans ce graphe : il est importé par `position.ty` et `circle.ty`, qui ne sont
pas importés par `main.ty`. Un `typr test` depuis la racine ne régénère donc ni `coords.ty` ni son
test. Le fichier imbriqué existant provient d'un build explicite de `coords.ty`.

## Reproduction

Build avec un chemin absolu :

```bash
typr build /home/fabrice/temp1/typr/framr/TypR/coords.ty
```

Résultat :

```text
tests/testthat/test-/home/fabrice/temp1/typr/framr/coords.R
```

Build avec un chemin relatif :

```bash
typr build TypR/coords.ty
```

Résultat :

```text
tests/testthat/test-coords.R
```

Build du projet depuis la racine :

```bash
typr build
```

Les modules importés peuvent encore produire un chemin imbriqué en `0.6.2`.

## Correction proposée

Depuis la racine du package :

```bash
rm -rf tests/testthat/test-
typr build --test TypR/coords.ty
```

Cela doit produire :

```text
tests/testthat/test-coords.R
```

Pour que `typr test` couvre aussi `coords.ty`, il faut rendre `coords.ty` atteignable depuis
`TypR/main.ty` (par exemple en important directement `coords.ty`, ou via `circle.ty`/`position.ty`).

En attendant une correction du chemin côté TypR, le build explicite de `coords.ty` avec un chemin
relatif reste le workaround le plus fiable.

## Contenu du test généré

```r
test_that("Move works" |> as.Character(), {
  `center` <- default()

  expect_equal(
    move(move(center, right), up),
    c(1L |> as.Integer(), 1L |> as.Integer()) |> identity()
  )
})
```

## Conclusion

Le bloc `Test` est valide et a été transpilé correctement. Les causes du problème sont :

1. un nom de fichier de test construit à partir d'un chemin absolu, créant un sous-dossier que
   `testthat` ne parcourt pas ;
2. l'absence de `coords.ty` dans le graphe d'imports de `TypR/main.ty`, donc son test n'est pas
   régénéré par `typr test`.
