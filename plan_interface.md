# Plan : interfaces de la bibliothèque standard

Établi le 2026-12-29 sur la branche `project-contracts`, compilateur 0.7.1, à partir de
`std_interfaces.md`. Rien n'est encore implémenté. Les états ci-dessous viennent de programmes exécutés
jusqu'à R, pas d'une lecture du code.

## Reprendre ici

1. Lire ce fichier, puis `typr decision show 0056`, `0057` et `0034`.
2. Rejouer les cas pour vérifier que l'état n'a pas changé :
   `for n in 0235 0236 0242 0243 0246 0247 0249; do target/debug/typr case run $n; done`
3. Commencer à l'étape 1.2 (1.1 est faite, non commitée).

## Décisions prises

- **0056 (acceptée)** : `Default` est une interface dont la méthode reçoit une valeur témoin,
  `default_of: (Self) -> Self`. Même forme pour `Parse` : `(Self, char) -> Option<Self>`.
- **0057 (acceptée)** : `Monoid<T>` est un record de fonctions, passé en premier argument.
  `Semigroup` reste une interface.
- **0034 (acceptée)** : S3 choisit la méthode par la classe du premier argument. Donc aucune méthode
  d'interface sans `Self` en premier paramètre, ni choisie par son type de retour.
- **`add`, `minus`, `mul`, `div` sont supprimées de la std** (validé le 2026-12-29) : les opérateurs
  existent déjà.

Brouillon, donc pas encore une contrainte : `rfcs/0000-parametrized-interfaces.md`.

## État vérifié

| Fonctionne | Ne fonctionne pas |
|---|---|
| Interfaces d'opérateurs (`+`, `-`, `*`, `<`) sur `int`, `num` et les records | `unique` sur un tableau de records littéraux avec un `eq` utilisateur (sans cas) |
| `Eq` et `Ord` sur `int`, `num`, `char`, `bool` (0236) | |
| Composition par `&` (`Additive & Multiplicative`, `Eq & Autre`) | Argument de type d'une interface : ignoré, non inféré (0243) |
| Méthode avec son propre générique (0244) | `[#N, T]` en premier paramètre, à l'exécution (0235) |
| `Self` dans `Option<Self>` ou `Step<Self>` (0241) | Un tableau brut ne satisfait aucune interface ; un alias, si |
| Interface sur un alias de data frame, avec une méthode écrite pour cet alias | `nrow` de la std ne rend pas un data frame `Tabular` |
| Interface `@pub` exportée d'un module puis importée par `use` | `int` satisfait `Fractional`, et `1 / 2` est un `int` qui vaut `0.5` |

La checklist `INTERFACE_CASES_CHECKLIST.md` coche 0243, mais ce cas est toujours `OPEN`.

## Étape 1 : le socle

Chaque correctif se termine par `typr case run`, `typr case freeze <id>` et le statut `fixed`.

### 1.1 Primitives dans `Eq` et `Ord` (0236) — fait le 2026-12-29

- `eq` et `compare` sont déclarées dans `ord.ty` pour `int`, `num`, `char`, `bool`, avec leurs méthodes
  dans `std.R`. `compare` rend -1, 0 ou 1.
- `NA` et `NaN` lèvent une erreur dans `eq` et `compare`. `sort` et `unique` sur un tableau atomique
  gardent le comportement de R et n'appellent pas ces méthodes : un `compare` utilisateur sur `int` est
  appelé directement, mais ne change pas l'ordre de `sort`.
- Un utilisateur peut toujours redéfinir `compare` pour `int`.
- `write_header` (`project.rs`) n'émet plus qu'un stub S3 par nom. Golden de 0222 régénéré.
- À reporter dans la documentation du site.

### 1.2 Tableaux génériques en premier paramètre (0235)

- `crates/typr-core/src/processes/transpiling/mod.rs`, bras `Lang::Let` (vers la ligne 2340) : le repli
  `.default` existe pour `Foreign<T>` et les interfaces pures, pas pour un tableau d'éléments génériques.
- Appliquer la même condition au code d'export des modules.

### 1.3 Division entière

- Cause : `` @`/`: (int, int) -> int `` dans `crates/typr-cli/configs/std/std_R.ty`, ligne 35.
- Créer le cas d'abord : `let r: int <- a / b` avec 1 et 2.
- **À trancher par le mainteneur** : `/` sur deux `int` rend `num` (recommandé, comme R), ou devient une
  division entière. Les deux changent une règle publiée : demander si un RFC est nécessaire.
- Vérifier ensuite que `int` ne satisfait plus `Fractional`, et que les cibles `r` et `rust` concordent.

### 1.4 Supprimer `add`, `minus`, `mul`, `div` (0242)

- `crates/typr-cli/configs/std/default.ty` : retirer les 8 signatures, et changer l'exemple de `map`
  qui utilise `add(1)`.
- Test à adapter : `crates/typr-cli/src/r_name_lint.rs` (vers 573). Contrôler aussi
  `context/vartype.rs` (822 à 825) et `lsp/handlers/document.rs` (155). Le test de
  `function_application.rs` (vers 2347) déclare son propre `@add` : il ne devrait pas changer.
- Réécrire 0242 pour attendre une erreur de type. C'est une suppression visible : la noter dans la
  documentation du site.
- La leçon 6 du tutoriel définit son propre `add` : elle n'est pas concernée.

### 1.5 Comparaisons (0246, 0247, 0249)

- 0246 et 0247 : `typing_comparison`, dans `crates/typr-core/src/processes/type_checking/mod.rs`.
- **À trancher pour 0246** : refuser `a < b` dans le corps faute de borne, ou à l'appel. Recommandé :
  dans le corps, comme pour l'arithmétique.
- Ces trois cas ne bloquent pas l'étape 2, sauf 0249 si une interface de la std définit un opérateur.

## Étape 2 : premier lot dans la std

Prérequis : 1.1 et 1.2. Un cas par interface, qui va jusqu'à l'exécution.

| Interface | Forme |
|---|---|
| `Additive` | `` { `+`: (Self, Self) -> Self, `-`: (Self, Self) -> Self } `` |
| `Multiplicative` | `` { `*`: (Self, Self) -> Self } `` |
| `Fractional` (après 1.3) | `` { `/`: (Self, Self) -> Self } `` |
| `Display` | `{ display: (Self) -> char }` |
| `Semigroup` | `{ combine: (Self, Self) -> Self }` |
| `Default` | `{ default_of: (Self) -> Self }` |
| `Parse` | `{ parse_as: (Self, char) -> Option<Self> }` |
| `Monoid<T>` | `list { empty: T, combine: (T, T) -> T }` |

- Écrire les lois dans la documentation : associativité, élément neutre, témoin jamais lu.
- `Monoid` s'annote (`let m: Monoid<int> <- :{ ... }`) : `T` n'est pas inféré depuis les champs.
- Fournir un corps R pour toute primitive déclarée conforme.
- Vérifier les collisions avec les noms de R et des packages : `combine` et `display` sont courants.
- `Hash` : à ajouter seulement avec un premier utilisateur concret.

## Étape 3 : interfaces paramétrées (0243)

1. Le mainteneur accepte ou amende `rfcs/0000-parametrized-interfaces.md`. Trois questions y restent
   ouvertes : génériques de méthode implicites ou déclarés, longueur des tableaux, `I<Any>`.
2. Implémenter : substitution (`interface_satisfaction.rs` et le bras interface de `is_subtype_raw`),
   puis inférence (`function_application.rs`), puis variable partagée (`signature_normalization.rs`).
3. Ajouter à la std :
   - `Foldable<T>` : `{ fold_with: (Self, U, (U, T) -> U) -> U }` ;
   - `Iterator<T>` : `{ has_next: (Self) -> bool, current: (Self) -> T, advance: (Self) -> Self }`.
     Cette forme immuable fonctionne déjà avec `int` à la place de `T`.

`for` sur un `Iterator<T>` demande un RFC séparé.

## Étape 4 : modules hors du noyau

- `stats` : `Distribution` et `OnlineStatistic` (`update_with`, `merge_with`, `finalize`). Elles
  marchent dès maintenant en `num` ; attendre l'étape 3 pour les généraliser. Séparer les lois
  discrètes et continues.
- `ml` : `Predictor<X, Y>`, `Transformer<X, Y>`, `Estimator<X, Y>`, après l'étape 3.
- `Tabular` : comprendre d'abord pourquoi `nrow` de la std ne compte pas comme méthode d'un data frame.
- `VectorLike`, `MatrixLike` : bloquées sur les tableaux bruts, car le lifting ne satisfait jamais une
  interface. Changer cela demande une décision.
- Le mode de distribution de ces modules reste à définir.

## Écarté ou reporté

| Interface | Raison |
|---|---|
| `Clone` | R copie déjà les valeurs |
| `From<T>`, `TryFrom<T>` | La source ne peut pas choisir la méthode ; une interface par cible (`into_char`) marche |
| `Functor`, `Applicative`, `Monad`, `Traversable` | Il faudrait `Self<A>`, que le brouillon de RFC ne propose pas |
| `Add<Other, Output>` | À réexaminer après l'étape 3 |
| `Numeric` global | Composer `Additive & Multiplicative` ; `Ord` reste à part |
| `TensorLike`, `Differentiable` | Aucun utilisateur pour l'instant |

## À chaque modification de la std

1. Régénérer les `.bin` de `crates/typr-core/configs/bin/` : `nu scripts/dev/update-std.nu`. Le script
   recompile lui-même et échoue si un `.ty` est ignoré.
2. Recompiler (`cargo build --workspace`) avant de tester avec `target/debug/typr`.
3. Copier `crates/typr-cli/configs/src/std.R` vers `crates/typr-mcp/data/std.R` : un test l'impose.
4. Régénérer la doc : `typr std doc --format md --output crates/typr-mcp/data/stdlib.md`.
5. Lancer `cargo test --workspace` et `typr case run`.
6. Préparer la documentation de `typr.github.io` pour la même release.

## Points annexes

- Échecs présents avant 1.1 (vérifiés sur `3dda151` sans modification) : 41 cas en `REGRESS` (golden
  périmés) et des tests de `cargo test --workspace` (`standard_library::tests`,
  `a_module_block_checks_alone_through_its_stand_in`, `module_and_use`,
  `wasm_platform_exports_scalar_functions`, ce dernier en échec sur la référence seulement).
- `typr decision check` échoue : 0053, 0054 et 0055 citent `croisements.md`, supprimé de l'arbre de
  travail. Restaurer le fichier ou retirer le lien.
- `/tmp` a atteint son quota le 2026-12-29 (2,5 Go dans `/tmp/claude-1000/s`). Si cela revient, lancer
  les cas avec `TMPDIR` pointant vers un dossier de `target/`.
