# Plan : interfaces de la bibliothèque standard

Établi le 2026-12-29 sur la branche `project-contracts`, compilateur 0.7.1, à partir de
`std_interfaces.md`. Les étapes 1 à 5 sont implémentées. Les états ci-dessous viennent de programmes exécutés
jusqu'à R, pas d'une lecture du code.

## Reprendre ici

1. Lire ce fichier, puis `typr decision show 0056`, `0057`, `0058` et `0034`.
2. Rejouer les cas pour vérifier que l'état n'a pas changé :
   `for n in 0235 0236 0242 0243 0244 0246 0247 0249 0252 0253 0254 0255 0256 0257 0258 0259 0260 0261 0262 0263 0264 0265 0266 0267 0268 0269 0270 0271 0272 0273 0274; do target/debug/typr case run $n; done`
   (tous `PASS`).
3. Les étapes 1 à 5 sont terminées (4 et 5 non commitées). La documentation de `typr.github.io` est à
   jour pour les étapes 1 à 5, non commitée dans le dépôt du site. Les mentions « À reporter dans la
   documentation du site » ci-dessous sont donc traitées. Restent : les RFC en brouillon
   (`int-division-returns-num`, `generic-comparison-needs-bound`) et `VectorLike`, `MatrixLike`, qui
   attendent une décision.

## Décisions prises

- **0056 (acceptée)** : `Default` est une interface dont la méthode reçoit une valeur témoin,
  `default_of: (Self) -> Self`. Même forme pour `Parse` : `(Self, char) -> Option<Self>`.
- **0057 (acceptée)** : `Monoid<T>` est un record de fonctions, passé en premier argument.
  `Semigroup` reste une interface.
- **0034 (acceptée)** : S3 choisit la méthode par la classe du premier argument. Donc aucune méthode
  d'interface sans `Self` en premier paramètre, ni choisie par son type de retour.
- **`/` entre deux `int` rend `num`**, comme R (2026-12-29).
- **`add`, `minus`, `mul`, `div` sont supprimées de la std** (validé le 2026-12-29) : les opérateurs
  existent déjà.

- **RFC `methods-on-wider-types` accepté** (2026-12-29) : voir l'étape 5.
- **RFC `parametrized-interfaces` accepté** (2026-12-29) : génériques de méthode implicites ; `I<Any>` sans
  turbofish.

## État vérifié

| Fonctionne | Ne fonctionne pas |
|---|---|
| Interfaces d'opérateurs (`+`, `-`, `*`, `<`) sur `int`, `num` et les records | `unique` sur un tableau de records littéraux avec un `eq` utilisateur (sans cas) |
| `Eq` et `Ord` sur `int`, `num`, `char`, `bool` (0236) | |
| Composition par `&` (`Additive & Multiplicative`, `Eq & Autre`) | |
| Méthode avec son propre générique (0244) | |
| `[#N, T]` en premier paramètre, à l'exécution (0235) | |
| `Self` dans `Option<Self>` ou `Step<Self>` (0241) | Un tableau brut ne satisfait aucune interface ; un alias, si |
| Méthode héritée d'un record ou data frame plus large ; data frames `Tabular` (0272, 0273) | Pas de méthode héritée pour les primitives, unions et tableaux |
| Interface `@pub` exportée d'un module puis importée par `use` | `int` et `num` mélangés (`1 / 2.0`) sont refusés (sans cas) |
| `1 / 2` est un `num` ; `int` ne satisfait pas `Fractional` (0252) | `I<A, B>(x)` ne se parse pas (un seul paramètre, sans cas) |
| Un retour `-> Self` est vérifié (0253) | |
| Arguments d'interface vérifiés et inférés (0243), type générique conforme (0264) | |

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

### 1.2 Tableaux génériques en premier paramètre (0235) — fait le 2026-12-29

- `needs_default_fallback` (`transpiling/mod.rs`) décide pour le `let` et pour l'export des modules :
  interface pure, `Foreign<T>`, ou tableau dont les éléments sont génériques, bornés (`Sg@A`), `Any` ou
  une interface pure. La méthode est alors aussi `name.default`.
- Une surcharge `f(x: T)` du même nom garde `.default` pour elle.
- Vérifié à la main dans un module (`@pub` et privé) avec des vecteurs d'`int`, `char`, `bool` et de
  records. 0235 est `fixed`, golden figé.
- Correctif de bug seulement : rien à reporter dans la documentation du site.

### 1.3 Division entière (0252, 0253) — fait le 2026-12-29

- `` @`/`: (int, int) -> num `` dans `std_R.ty`. Le R émis ne change pas. La cible `rust` élargit les deux
  opérandes en `f64`, donc les deux cibles concordent (test `rust_target.rs` adapté).
- `int` satisfaisait encore `Fractional` : n'importe quel type de retour répondait à `-> Self`, pour toute
  interface. Corrigé dans `signatures_compatible` (`interface_satisfaction.rs`), cas 0253.
- RFC en brouillon : `rfcs/0000-int-division-returns-num.md`, à accepter ou amender.
- Il n'y a pas de division entière (`%/%`) : `as_integer(a / b)` pour l'instant.
- À reporter dans la documentation du site (rupture : `let q: int <- a / b` est refusé).

### 1.4 Supprimer `add`, `minus`, `mul`, `div` (0242) — fait le 2026-12-29

- Les 8 signatures sont retirées de `default.ty`, et l'exemple de `map` utilise une fonction anonyme.
- `context/vartype.rs` les préchargeait aussi en `(T, T) -> T` : `set_default_var_types` est supprimée
  (dans `vartype.rs` et `context/mod.rs`). Sans cela `add(1, 2)` passait encore le typage.
- Test `r_name_lint.rs` adapté (`join`, `split`). 0242 attend maintenant une erreur de type, `fixed`,
  golden figé. Golden de 0222 régénéré (seuls les quatre stubs S3 disparaissent).
- À reporter dans la documentation du site (suppression visible). Les pages qui appellent `add` ne
  semblent pas dépendre de la std, à confirmer lors de la mise à jour.

### 1.5 Comparaisons (0246, 0247, 0249) — fait le 2026-12-29

- 0246, tranché par le mainteneur : la comparaison est refusée **dans le corps** si la borne du générique
  ne déclare pas l'opérateur (`Lt@A`). `<` ne donne pas `>`. Un data frame borné garde celle de R.
- 0247 : les opérandes sont généralisés (`Type::generalize`), y compris dans `vectorized_comparison`.
- 0249 : un opérateur du groupe `Ops` de R n'est plus émis en `.default` (`needs_default_fallback`). Le
  dispatch interne de R ne cherche jamais `.default` ; seul `NextMethod` dans `Ops.Integer` le trouvait.
  Une interface de la std peut donc définir un opérateur.
- Les trois cas sont `fixed`, golden figé.
- RFC en brouillon : `rfcs/0000-generic-comparison-needs-bound.md`, à accepter ou amender.
- À reporter dans la documentation du site (rupture : comparer deux `T` sans borne est refusé).
- Antérieur et non traité : `a == null` avec `a: T` est refusé (sans cas).

## Étape 2 : premier lot dans la std

Fait le 2026-12-29, dans `crates/typr-cli/configs/std/interfaces.ty` (nouveau, ajouté à
`standard_library.rs`), avec les corps R dans `std.R`. Cas 0254 à 0261, un par interface, `fixed`.

| Interface | Forme |
|---|---|
| `Additive` | `` { `+`: (Self, Self) -> Self, `-`: (Self, Self) -> Self } `` |
| `Multiplicative` | `` { `*`: (Self, Self) -> Self } `` |
| `Fractional` | `` { `/`: (Self, Self) -> Self } `` |
| `Display` | `{ display: (Self) -> char }` |
| `Semigroup` | `{ combine: (Self, Self) -> Self }` |
| `Default` | `{ default_of: (Self) -> Self }` |
| `Parse` | `{ parse_as: (Self, char) -> Option<Self> }` |
| `Monoid<T>` | `list { empty: T, combine: (T, T) -> T }` |

Primitives conformes (`int`, `num`, `char`, `bool`, sauf mention) :

- `Additive`, `Multiplicative` : `int`, `num` ; `Fractional` : `num` seulement. Les opérateurs existaient.
- `Display`, `Default`, `Parse` : les quatre. `display(true)` rend `"TRUE"`, comme R. Les défauts sont
  `0`, `0.0`, `""`, `false`. `parse_as` rend `.None` sur un texte invalide (`"4.2"` pour un `int`) ;
  pour un `bool`, il accepte `true`, `TRUE`, `false`, `FALSE`.
- `Semigroup` : aucune. `int` a deux opérations (somme, produit).

À savoir :

- `std.R` fournit `as.Monoid` : un alias de record déclaré par la std n'a pas de constructeur émis dans
  le projet.
- Les types et fonctions utilisateur du même nom (`Default`, `Display`, `Monoid`, `display`, `combine`)
  prennent le dessus (vérifié à la main). Collisions avec les packages R (`dplyr::combine`) : non testées.
- Tout projet reçoit les stubs S3 `display`, `default_of` et `parse_as`.
- `default_of: (int) -> int` ajoute ce type de fonction aux alias de la std : une fonction utilisateur de
  cette forme est étiquetée `as.Function82` au lieu de `as.Generic`. Golden de 0084, 0210 et 0222 régénérés.
- Les lois sont écrites en commentaires dans `interfaces.ty` ; `typr std doc` ne les reprend pas.
- `Hash` : à ajouter seulement avec un premier utilisateur concret.
- À reporter dans la documentation du site (ajout).

## Étape 3 : interfaces paramétrées (0243)

Fait le 2026-12-29, selon `rfcs/0000-parametrized-interfaces.md`.

- Les arguments sont substitués dans les méthodes (`instantiate_interface`). Un générique de méthode est
  marqué `U'` et reste opaque : une implémentation qui n'accepte que `int` est refusée.
- `match_interface` (`interface_satisfaction.rs`) infère `T` à partir des méthodes de l'argument, y compris
  pour un type générique (`Box<T>`) et à travers l'export d'un module.
- `I` et `I<A>` sans suffixe partagent une variable par interface **et** arguments.
- Déclarations refusées (nouveau code T087) : paramètre inutilisé, générique de méthode présent seulement
  dans le retour. Un appel refusé dit quelle méthode ne convient pas (T042).
- `Foldable<T>` et `Iterator<T>` sont dans `interfaces.ty` (0262, 0263). Aucune primitive ne les satisfait.
- R émis inchangé.
- À reporter dans la documentation du site (ajout et rupture : un mauvais argument d'interface est refusé).

Limites : dans un module exporté, deux paramètres de la même interface ne sont pas liés, et l'appel refusé
garde le message général. La conservation de la longueur d'un tableau inféré (`Iter<[2, int]>`) n'est pas
testée. `for` sur un `Iterator<T>` demande un RFC séparé.

## Étape 4 : modules hors du noyau

Fait le 2026-12-29. Emplacement tranché par le mainteneur (décision 0058, acceptée) : dans la std, en
fichiers séparés toujours chargés (`stats_interfaces.ty`, `ml_interfaces.ty`), faute de module std
optionnel. Cas 0266 à 0271, un par interface, `fixed`.

| Interface | Forme |
|---|---|
| `ContinuousDistribution` | `density`, `cdf`, `quantile` : `(Self, num) -> num` ; `sample: (Self, int) -> [#N, num]` |
| `DiscreteDistribution` | `mass: (Self, int) -> num` ; `cdf`, `quantile -> int`, `sample -> [#N, int]` |
| `OnlineStatistic<X, R>` | `update_with: (Self, X) -> Self`, `merge_with: (Self, Self) -> Self`, `finalize: (Self) -> R` |
| `Predictor<X, Y>` | `predict: (Self, X) -> Y` |
| `Transformer<X, Y>` | `fit: (Self, X) -> Self`, `transform: (Self, X) -> Y` |
| `Estimator<X, Y>` | `fit: (Self, X, Y) -> Self`, `predict: (Self, X) -> Y` (donc aussi un `Predictor`) |

- Aucune primitive ne les satisfait : aucun R émis. Un type utilisateur du même nom prend le dessus
  (vérifié à la main avec `Predictor`).
- Les lois sont en commentaires dans les deux fichiers.
- Un retour borné s'écrit `Estimator<X, Y>@E`, pas `E` (« both a free generic and a bound id »).

`Tabular` n'a pas pu être ajoutée à cette étape : voir l'étape 5.

`VectorLike`, `MatrixLike` : toujours bloquées sur les tableaux bruts, car le lifting ne satisfait jamais
une interface. Changer cela demande une décision.

## Étape 5 : méthodes d'un type plus large, `Tabular`

Fait le 2026-12-29, selon `rfcs/0000-methods-on-wider-types.md` (accepté).

- Un record ou un data frame sans méthode propre prend celle d'un record ou data frame plus large
  (`wider_method`, `interface_satisfaction.rs`). La méthode propre gagne, puis la plus étroite ; deux
  méthodes sans lien n'en donnent aucune.
- Plus restreint que le brouillon initial : `Any`, génériques, interfaces, unions, primitives et tableaux
  ne participent pas, faute de vérification à l'exécution.
- Le type de retour n'est pas réécrit : `-> Self` n'est pas satisfait par une méthode héritée.
- R émis inchangé.
- `Tabular` (`nrow`, `ncol`) est dans `interfaces.ty`. Cas 0272 à 0274, `fixed`.
- Vérifié : `typr case run` donne `PASS=199`, `REGRESS=41` ; mêmes échecs de `cargo test --workspace`.
- Site : `interfaces.md` et `stdlib.md` complétées, leurs exemples passent. `npm run check:examples`
  signale 9 blocs en échec dans d'autres fichiers, non examinés.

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

- Vérifié après l'étape 4 : `typr case run` donne `PASS=196`, `REGRESS=41` (même nombre qu'avant). Les
  échecs de `cargo test --workspace` sont ceux déjà connus ; les deux de `standard_library::tests` sont
  les mêmes sans la modification.
- Vérifié après l'étape 3 : mêmes échecs de `cargo test --workspace` qu'avant et mêmes 41 `REGRESS` qu'à
  `9ab3dbd` (`PASS=190`). `typr ledger check` échoue avec les deux mêmes erreurs sur `9ab3dbd` (`spec.lock`,
  témoin 0046).
- Vérifié après l'étape 2 : `cargo test --workspace` échoue sur les mêmes tests qu'avant, et
  `typr case run` donne `PASS=185`, `REGRESS=41` (les mêmes qu'à `553d67c`).
- Observé à l'étape 2 : après une recompilation du compilateur, `typr run` sur un projet inchangé garde
  l'ancien `R/std.R` tant que `.typr_cache` existe. Non vérifié après un changement de version.
- `/tmp` a un quota : ne pas y mettre un `target/` de référence.
- Vérifié après 1.2 : `typr case run` ne change que pour 0235. `formals_diff_flags_a_missing_export…`
  (`typr-cli`) échoue parfois dans la suite complète et réussit à la relance : test instable.
- Vérifié après 1.3 : mêmes échecs de tests et mêmes 41 `REGRESS` qu'avant le correctif de `Self`.
- Échecs présents avant 1.1 (vérifiés sur `3dda151` sans modification) : 41 cas en `REGRESS` (golden
  périmés) et des tests de `cargo test --workspace` (`standard_library::tests`,
  `a_module_block_checks_alone_through_its_stand_in`, `module_and_use`,
  `wasm_platform_exports_scalar_functions`, ce dernier en échec sur la référence seulement).
- `typr decision check` passe (57 décisions, 2026-12-29).
- Vérifié après 1.5 : aucun nouvel échec de `cargo test --workspace` ni de `typr case run`
  (`PASS=177`, `REGRESS=41`). Le test `plain_comparisons_need_no_definition` a été adapté.
- Vérifié après 1.4 : aucun nouvel échec de `cargo test --workspace` ni de `typr case run`
  (`PASS=174` avec 0242 en plus, `REGRESS=41` comme avant).
- `/tmp` a atteint son quota le 2026-12-29 (2,5 Go dans `/tmp/claude-1000/s`). Si cela revient, lancer
  les cas avec `TMPDIR` pointant vers un dossier de `target/`.
