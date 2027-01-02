### E21 — Réimplémenter `hms` et passer sa suite de tests

- Fichiers : `TypR/main.ty` (source), `R/`, `NAMESPACE`, `man/` (générés), `tests/testthat/` (suite de `hms` 1.1.4, intacte), `verifier.R`, `comparaison.R`.
- TypR : ⚠️ + 🐛. La suite passe, avec des contournements, dont plusieurs pour des bugs du compilateur.
- Version : `typr-cli` 0.7.2, binaire du 2027-01-02 ; R 4.6.1.

| Contrôle | Résultat |
|---|---|
| Suite de `hms`, package installé | **41/41 blocs, 255 assertions** (3 blocs sautés si `lubridate` est absent) |
| `typr test` | 255 PASS, 0 FAIL |
| Comparaison avec le vrai `hms` | **42/43 sondages identiques** |
| `R CMD check --no-manual` | 0 ERROR, 3 WARNING, 1 NOTE (stubs et prélude générés, signatures S3) |
| Temps, 1000 × `hms(1)` | 256 ms contre 166 ms |
| Temps, `format()` sur 100 000 valeurs | 557 ms contre 647 ms (mesure unique, même ordre de grandeur) |

L'écart restant est un libellé : `new_hms("a")` échoue au dispatch (`no applicable method`), pas dans `vec_assert()`.

- Verdict : **marche**, mais la suite seule donnait une image trop favorable. À 41/41, il restait 14 écarts sur 43, dont `round_hms()` inutilisable hors du package. Les tests de `hms` s'exécutent dans le namespace et ne peuvent pas le voir.

#### Part de TypR pur

Hors commentaires, 372 lignes dont 205 dans des blocs `R { }` (le rendu `pillar`, repris tel quel, en pèse une bonne part). Sur 78 fonctions : 27 en TypR pur, 7 mixtes, 44 en R typé seulement par la signature.

En TypR pur : toute l'arithmétique (`days` … `tic_of_second`), `decompose`, les arrondis et `digits_to_secs`. En R : le dispatch S3, les attributs, `missing()`, `NextMethod()`, `!!!`, et le texte vectorisé.

#### Améliorations récentes confirmées

| Sujet | Constat |
|---|---|
| Callbacks (BUG-07, E05) | ✅ `round_with(x, pas, f)` transmet `f` intact |
| `null` en premier argument (case 0313) | ✅ `digits_to_secs(null, 1.0)` : méthodes `.NULL` et `.numeric` émises |
| Appel sans argument (CONCEPTION-07, E13) | ✅ `new_hms()` |
| `match` sur `num \| null` | ✅ `d as num => …` |
| Raffinement par `if` | ✅ type affiné dans chaque branche (mais voir n° 6) |
| Méthodes S3 `a__b__c`, `` `[<-.hms` `` | ✅ émises et enregistrées, sauf n° 7 |

#### Bugs et limites trouvés

Chacun a été reproduit dans un package minimal ou un fichier isolé, hors de `hms`.

| # | Gravité | Constat | Contournement |
|---|---|---|---|
| 1 | 🐛 haute | **`erase()` est sans effet dans tout package installé.** `std.R` crée `.typr_registry` (environnement des tags), puis `R/typr_registry.R`, chargé en dernier, l'écrase par une `list()` du même nom. | `unclass()` |
| 2 | 🐛 haute | **Fonction exportée sur un `Foreign` inutilisable hors du package.** `f.default` est écrite, mais absente de `NAMESPACE` (`no applicable method`). Proche du case 0184. | `#' @rawNamespace S3method(f, default)` |
| 3 | 🐛 haute | **Attacher le package casse base R** : `sum(c(1, 2))`, `max(1, 2)`, `min(c(2, 1))`, `head(1:3, 1)`, `factor("a")`, `get("pi")` échouent. Un package de 9 fonctions exporte 84 noms, dont 37 masquent R. Élargit les cases 0183, 0318, 0319. | aucun |
| 4 | 🐛 haute | **Une méthode S3 pour `seq` ou `unique` vise le générique de TypR**, pas celui de base : `base::seq(x)` l'ignore. | `registerS3method()` dans `.onLoad` |
| 5 | 🐛 moyenne | **Fuite de classe sur les vecteurs de longueur 1** : `xs * 2.0` rend la classe `Number` si `length(xs) == 1`, rien si 2. Aussi : un retour `char` porte `Character`, un retour `bool` garde `typed_dim`. | `unclass()`, `R { }` |
| 6 | 🐛 moyenne | `-d` est refusé (T042) si `d` vient d'être raffiné : `if (d >= 0.0) { -d }`. | `0.0 - d` |
| 7 | 🐛 moyenne | `vec_cast__hms__character` avec `x: [char]` est enregistrée sous `vec_cast.hms` et non `vec_cast`, car le dernier segment égale la classe du paramètre (`transpiling/mod.rs`, `strip_suffix`). | `x: Any` |
| 8 | 🐛 moyenne | Une méthode sur `[(num \| na)]` est émise en `.ArrayN` : `f(c(1, 2))` ne la trouve pas. | `x: Any` |
| 9 | ❌ | `[num \| na]` ne se parse pas (il faut `[(num \| na)]`), et `xs * 2.0` y est refusé. | passer par `[num]` |
| 10 | ❌ | Une fonction `@extern` n'est pas une valeur : `app(xs, round)` → `UnknownFunction`. | l'envelopper dans `fn` |
| 11 | ❌ | `UseMethod()` est inutilisable dans une `fn` (corps enveloppé dans `{ } \|> identity()`), et `function(x, ...)` ne se parse pas. | `let f <- R { function(x, ...) … }` |
| 12 | 🧭 | `...args` est évalué d'office : plus de paresse, et `check_dots_used()` ne signale rien. | fonction R brute |
| 13 | 🧭 | `R { … }` est refusé comme condition de `if`, et une fonction ne peut pas en appeler une définie plus bas. | `let` annoté, réordonner |

- Codes de diagnostic : T042 (n° 6, 9, 10), erreurs de syntaxe `Unknown element` (n° 9, 11). Les n° 1 à 5, 7, 8 et 12 passent `typr check` sans aucun message et n'apparaissent qu'à l'exécution.
- Ce que cela dit de TypR :
  - **Le typeur est en avance sur le R émis.** Les bugs sérieux sont presque tous à la frontière du package : ce qui est exporté, enregistré, effacé. Les E01–E20 exécutaient surtout des scripts, où ils restent invisibles.
  - **`NA` n'a pas encore de place en statistique.** Le choix est entre `[num]`, qui accepte `NA` en silence, et `[(num | na)]`, qui interdit le calcul. Un record refuse `NA` sans `| na`, donc le même vecteur est valide ou non selon l'endroit.
  - **Une classe S3 existante ne se déclare pas.** `Hms` est un `Foreign<Any>` : le typeur ne distingue pas un `hms` d'un autre objet R. Il manque de quoi lier un type `opaque` à une classe R donnée (`"hms"`).

#### Priorités proposées

1. N° 1 : renommer l'un des deux `.typr_registry`. Sans doute très court, et la RFC 0033 en dépend.
2. N° 2 et 4 : enregistrer les méthodes `.default`, et viser le générique de base quand il existe.
3. N° 3 : ne plus exporter les stubs de la bibliothèque standard.
4. N° 8 et 9 : arithmétique et dispatch sur `num | na`.
