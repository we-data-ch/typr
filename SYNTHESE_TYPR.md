# Synthèse des rendus — TypR phase 2 (E01–E20)

> **Objectif de ce document** : regrouper les observations des 20 exercices pour guider les décisions d'amélioration du langage et du compilateur TypR. Chaque problème est décrit avec sa fréquence d'occurrence, son impact, un exemple minimal reproductible et une proposition de traitement.

---

## Vue d'ensemble des résultats

| Symbole | Signification | Occurrences |
|---------|--------------|-------------|
| ✅ | Fonctionne sans contournement | E02, E09, E12, E18 |
| ⚠️ | Fonctionne avec contournement | E01, E03, E04, E07, E08, E13, E14, E15, E16, E17, E20 |
| ❌ | Échec alors que la sémantique est claire | E06, E19 |
| 🐛 | Bug du compilateur / R généré incorrect | E05, E10, E11 |
| 🧭 | Problème de philosophie / conception | (transversal à plusieurs exercices) |

---

## Problèmes classés par priorité

### P0 — Bloquants : la sémantique est claire, TypR dit non

---

#### BUG-01 · Promotion numérique `int / int → num` absente

**Fréquence** : E01, E14, E16, E17 (signal préliminaire signalé dans AGENT.md)  
**Code diagnostique** : `T042`  
**Impact** : bloque les calculs statistiques les plus basiques — moyenne, standardisation, Welford — sans aucun contournement TypR pur.

**Exemple minimal** :

```typr
let n: int <- 10;
let s: num <- 42.0;
let mean: num <- s / n;   // T042: No signature of '/' matches (num, int)
```

**Observation** : `int / int` et `num / int` ne sont pas dans les signatures de `/`. Pourtant R et tous les langages de statistique considèrent `int / int → num` comme naturel. L'exercice E17 (Welford) et E14 (standardisation `sd`) ont tous deux dû encapsuler ces divisions dans un bloc `R {}`.

**Ce qu'il faut faire** :  
Ajouter les signatures `(int, int) -> num`, `(num, int) -> num` et `(int, num) -> num` à l'opérateur `/` dans `std.ty`. Ces trois cas sont mathématiquement sûrs et unanimement attendus. L'absence de promotion implicite `int → num` dans `*`, `+`, `-` peut rester stricte si voulu, mais `/` a une sémantique propre qui force le passage à la virgule flottante.

---

#### BUG-02 · Dispatch des interfaces paramétrées (`__RIGID_0`)

**Fréquence** : E06, E16 (signal préliminaire signalé dans AGENT.md)  
**Code diagnostique** : `T042`  
**Impact** : toute fonction polymorphe acceptant une interface paramétrée comme `Predictor<num, num>` ou `Estimator<X, Y>` est bloquée. C'est exactement le cas d'usage documenté des interfaces dans TypR.

**Exemple minimal** (E06) :

```typr
interface Predictor<A, B> {
  predict: (Self, A) -> B;
}

fn evaluate(m: Predictor<num, num>, x: num) -> num {
  predict(m, x)   // T042: No signature of 'predict' matches (__RIGID_0, num)
}
```

**Observation** : le type-checker traite `m` comme une variable de type rigide `__RIGID_0` et n'unifie pas les implémentations concrètes (`Line`, `Constant`) avec les signatures de `predict`. Les appels directs `predict.Line(m, x)` fonctionnent, ce qui confirme que la génération S3 est correcte ; c'est la résolution du polymorphisme paramétré à l'appel de site qui est cassée.

**Ce qu'il faut faire** :  
Lors de la vérification d'un appel `f(x)` où `x: I<A, B>` (interface paramétrée), le type-checker doit consulter les signatures issues des implémentations de `I` et vérifier que tous les implémenteurs satisfont le type attendu, plutôt que de traiter `__RIGID_0` comme un type opaque inconnu. Concrètement : résoudre les bounds d'une variable de type rigide avant de chercher une signature.

---

#### BUG-03 · Types union récursifs rejetés au parsing

**Fréquence** : E19  
**Code diagnostique** : aucun (erreur de syntaxe : `Unknown element`)  
**Impact** : bloque toute représentation d'AST, d'arbre ou de structure de données récursive. C'est une limite fondamentale pour un langage destiné au « code by design » dans des domaines complexes.

**Exemple minimal** (E19) :

```typr
type Expr <-
  | .Num(num)
  | .Add(Expr, Expr)    // référence récursive → Unknown element
  | .Mul(Expr, Expr);
```

**Observation** : les unions étiquetées non récursives (E02, E03) fonctionnent. La récursivité dans le payload est ce qui déclenche l'erreur de syntaxe, avant même le type-checker.

**Ce qu'il faut faire** :  
Autoriser les références récursives dans les payloads d'union étiquetée. La vérification de terminaison (toute branche doit avoir un cas de base non récursif) peut être faite au type-check. La génération R peut utiliser des listes nommées classiques ; l'évaluation récursive suit naturellement avec `match`.

---

#### BUG-04 · `as.Result()` absent du code généré

**Fréquence** : E11  
**Code diagnostique** : aucun (erreur runtime : `could not find function "as.Result"`)  
**Impact** : toute utilisation de `Result<T>` comme type de retour produit un R invalide. Or `Result<T>` est central à la gestion d'erreurs propre en TypR.

**Exemple minimal** (E11) :

```typr
fn safe_read(path: char) -> Result<char> {
  R { tryCatch(readLines(path), error = function(e) .Err(e$message)) }
}
```

Le R généré contient `as.Result(...)` mais le transpileur n'émet pas la définition de `as.Result`. Le type-checker accepte, le runtime échoue.

**Ce qu'il faut faire** :  
Le transpileur doit émettre un constructeur `as.Result` (et plus généralement `as.<UnionGénérique>`) pour toute union paramétrée utilisée comme type de retour. La logique de génération des unions concrètes (`as.WindowResult` dans E03) existe déjà et peut être généralisée.

---

#### BUG-05 · `as!` ne pose pas la classe S3 du record

**Fréquence** : E01  
**Code diagnostique** : aucun (erreur runtime : `UseMethod("revenue") : pas de méthode applicable pour un objet de classe "list"`)  
**Impact** : la conversion de frontière `as!` est documentée comme la manière de valider des données R externes et de les ramener dans le monde typé. Si la valeur produite n'a pas la classe S3 correcte, toutes les méthodes TypR sur ce type sont inaccessibles.

**Exemple minimal** (E01) :

```typr
let s: Sale <- raw as! Sale;   // validate_Sale(raw) — retourne une list sans classe "Sale"
revenue(s)                     // UseMethod : pas de méthode pour "list"
```

**Ce qu'il faut faire** :  
`validate_<T>` (généré par `as!`) doit appeler `structure(..., class = c("Sale", ...))` ou `as.Sale(...)` sur la valeur validée avant de la retourner. La classe S3 est la colonne vertébrale du dispatch runtime ; la omettre après validation casse immédiatement la frontière.

---

#### BUG-06 · Dispatch S3 sur union littérale (`Union0`)

**Fréquence** : E01  
**Code diagnostique** : aucun (erreur runtime : `UseMethod("new_sale") : pas de méthode pour "c('character', 'Character', 'Any')"`)  
**Impact** : toute fonction dont le premier paramètre est une union de littéraux (ex. `"apple" | "pear"`) est inaccessible via l'appel générique.

**Observation** : TypR génère `new_sale.Union0` mais n'émet pas `as.Union0` pour les chaînes de caractères ordinaires. Les littéraux reçoivent la classe `c("character", "Character", "Any")` au lieu de `c("Union0", ...)`.

**Ce qu'il faut faire** :  
Soit émettre un wrapper `as.Union0(x)` qui ajoute la classe `Union0` à toute valeur de type correspondant, soit changer la stratégie de dispatch pour les unions littérales (utiliser la classe du type concret plutôt qu'une classe synthétique anonyme).

---

#### BUG-07 · Callbacks traversant un wrapper renommés en `.default`

**Fréquence** : E05  
**Code diagnostique** : aucun (erreur runtime : `object 'p.default' not found`)  
**Impact** : toute composition fonctionnelle (passer une fonction comme argument à une autre fonction) est cassée au runtime dès qu'un wrapper intermédiaire est impliqué.

**Exemple minimal** (E05) :

```typr
fn my_filter(xs: [int], p: (int) -> bool) -> [int] { filter(xs, p) }
my_filter(xs, fn(x) { x > 2 })
```

Le R généré contient `filter(xs, p.default)` au lieu de `filter(xs, p)`.

**Ce qu'il faut faire** :  
Le transpileur ne doit pas suffixer `.default` aux noms de paramètres de type fonction. Les paramètres de type flèche doivent être transmis tels quels ; le suffixe `.default` ne doit être appliqué qu'aux méthodes S3 définies au niveau module, pas aux variables locales de type fonction.

---

### P1 — Limitations de conception à traiter

---

#### CONCEPTION-01 · `State<T>` : dispatch générique instable au runtime

**Fréquence** : E10  
**Impact** : `State<T>` est accepté statiquement mais les appels polymorphes échouent avec `pas de méthode pour 'increment/current' applicable pour un objet de classe "State"`.

**Observation** : le type-checker génère `increment.State0` et `get.State`, des noms de méthodes différents selon le site de définition. Quand le dispatch cherche `increment` sur un objet de classe `"State"`, il ne trouve pas `increment.State0`.

**Ce qu'il faut faire** :  
Unifier la convention de nommage des méthodes S3 pour `State<T>` : soit toujours `<méthode>.State`, soit toujours `<méthode>.State<T>` avec un nom canonique. Le type-checker doit aussi rejeter statiquement `set(counter, "wrong")` — une valeur de type incompatible dans `set` ne devrait pas passer le check.

---

#### CONCEPTION-02 · Types fantômes paramétrés non discriminants

**Fréquence** : E04  
**Impact** : `Id<Patient>` et `Id<Treatment>` ont la même représentation runtime et acceptent les mêmes appels, annulant l'intérêt du type fantôme.

**Observations** :
- `opaque Id<E> <- int` compile, mais `Id<int>` et `Id<num>` acceptent les mêmes appels.
- `Id<Patient>` (alias utilisateur comme paramètre fantôme) provoque une panique interne : `Alias(...) is not yet implemented`.

**Ce qu'il faut faire** :  
Deux niveaux de travail indépendants :  
1. Corriger la panique sur `Alias(...)` — les alias utilisateur doivent être résolus avant d'entrer dans le moteur de génériques.  
2. Rendre les paramètres fantômes discriminants au type-check : `Id<Patient>` et `Id<Treatment>` ne doivent pas unifier même si leur représentation runtime est identique.

---

#### CONCEPTION-03 · Promotion de type dans les paramètres fantômes (`opaque` + `as!`)

**Fréquence** : E04  
**Impact** : `42 as! PatientId` est le seul chemin pour construire une valeur opaque, mais la représentation runtime reste `int` sans marquage S3 distinct, donc le dispatch sur `PatientId` ne fonctionne pas comme attendu.

**Ce qu'il faut faire** :  
Décider explicitement si les types opaques scalaires portent une classe S3 à l'exécution. Aujourd'hui ils ne le font pas, ce qui rend leur distinction purement statique (utile mais surprenant). Si la décision est de rester purement statique, la documenter clairement et ajouter un avertissement sur l'absence de dispatch runtime.

---

#### CONCEPTION-04 · Vérification de longueur vectorielle absente pour les opérations vecteur×vecteur

**Fréquence** : E07  
**Impact** : `xs + ys` avec `xs: [Interval]` (2 éléments) et `ys: [Interval]` (1 élément) est accepté statiquement, puis échoue silencieusement au runtime.

**Observation** : la levée automatique (`vec_apply`) est correcte pour vecteur+scalaire. Le cas vecteur+vecteur de tailles différentes n'est pas capturé et R ne recycle pas des records structurés comme il recycle les scalaires.

**Ce qu'il faut faire** :  
Deux options :  
1. Injecter une garde runtime `stopifnot(length(xs) == length(ys))` dans tout `vec_apply` à deux arguments vectoriels.  
2. À terme, introduire des longueurs symboliques (`[#N]`) pour les vecteurs et vérifier l'égalité des dimensions au type-check — cohérent avec ce que font déjà `#N` dans E16.

---

#### CONCEPTION-05 · Couplage compilateur/runtime : helpers `as.Array0` / `as.Array2` absents du `std.R`

**Fréquence** : E07  
**Impact** : `typr build` réussit mais le R généré contient des appels à `as.Array0()` / `as.Array2()` absents de `std.R`. L'exécution échoue « out of the box ».

**Ce qu'il faut faire** :  
`typr build` doit soit émettre ces helpers dans le R généré, soit les inclure dans `std.R`. Un build réussi doit produire un R exécutable sans manipulation manuelle supplémentaire.

---

#### CONCEPTION-06 · `Result<T>` et unions génériques : implémentation incomplète

**Fréquence** : E03, E11  
**Observations** :
- Dans E03, `Result<T>` avec `T = Window` provoque une panique interne `Alias("Window", [], false, ...) is not yet implemented`.
- Dans E11, le transpileur émet `as.Result()` sans le définir.
- Contournement : déclarer une union concrète (`WindowResult <- .Ok(Window) | .Err(char)`) fonctionne mais perd la généricité.

**Ce qu'il faut faire** :  
`Result<T>` doit être traité comme un type de première classe par le compilateur :  
1. Résoudre les alias dans les paramètres de type avant toute panique.  
2. Générer `as.Ok`, `as.Err`, `as.Result` comme constructeurs/wrappers standard.  
3. Documenter si `Result<T>` est dans la stdlib ou doit être déclaré localement.

---

#### CONCEPTION-07 · Appels sans argument ou nommés : résolution S3 fragile

**Fréquence** : E13  
**Observation** : `make_config()` (sans argument) ou avec arguments nommés ne route pas correctement vers la méthode générée ; l'appel manuel `make_config.numeric0(...)` est nécessaire dans les tests.

**Ce qu'il faut faire** :  
Quand tous les paramètres ont des valeurs par défaut, le générique S3 ne peut pas dispatcher sur le type du premier argument absent. Options :  
1. Générer une méthode `.default` qui route vers l'implémentation concrète quand les paramètres par défaut sont utilisés.  
2. Changer la stratégie de dispatch pour les fonctions « constructeur » (premier appel sans argument) vers un dispatch par arité ou par name-of-function direct.

---

#### CONCEPTION-08 · `if` : syntaxe avec parenthèses obligatoire

**Fréquence** : E03  
**Observation** : `if condition { ... }` (sans parenthèses) produit une erreur de syntaxe ; `if (condition) { ... }` compile.

**Ce qu'il faut faire** :  
Si la syntaxe sans parenthèses est dans la spec, corriger le parseur. Si la syntaxe avec parenthèses est la convention choisie, la documenter explicitement — les agents qui écrivent du TypR s'attendent au contraire.

---

#### CONCEPTION-09 · Fonctions R avec points dans le nom : friction `@extern`

**Fréquence** : E01, E12, E14  
**Observation** : `is.na`, `write.csv`, `file.rename`, `base::sd` nécessitent tous un alias `@extern(r = "base::is.na") is_na: (Any) -> bool`. C'est une friction constante pour un langage ciblant des statisticiens R.

**Ce qu'il faut faire** :  
Deux options complémentaires :  
1. Permettre les noms entre backticks dans les déclarations `@extern` : `` @extern `is.na`: (Any) -> bool ``.  
2. Enrichir `std.ty` avec les externals R les plus courants (`is.na`, `is.null`, `nchar`, `paste`, `paste0`, `sprintf`, `sd`, `var`, `cor`, `write.csv`, `read.csv`, `file.rename`, `on.exit`, `tryCatch`). Ces fonctions apparaissent dans au moins 3 exercices chacune.

---

#### CONCEPTION-10 · `dplyr` et NSE : hors du système de types

**Fréquence** : E15  
**Observation** : `dplyr::mutate`, `group_by`, `summarise`, `filter` passent intacts dans `R {}` avec `Foreign<Any>`. Les erreurs de noms de colonnes, les fautes de frappe dans les expressions NSE et la structure du résultat sont invisibles au type-checker.

**Ce qu'il faut faire** :  
Ce cas est documenté comme une limitation de philosophie connue (`🧭`). La voie long terme est de modéliser les schémas de data.frame dans le type system (ex. `df[col1: int, col2: char, ...]`) et de générer les appels `dplyr` depuis des opérations typées. À court terme : documenter clairement que `dplyr` exige `R {}` et n'est pas vérifié.

---

#### CONCEPTION-11 · `on.exit` et ressources : hors du type system

**Fréquence** : E12  
**Observation** : la gestion de ressources (`on.exit(unlink(tmp), add = TRUE)`) reste dans `R {}`. TypR n'a pas de notion de "scope de ressource" ou d'effet `Finally`.

**Ce qu'il faut faire** :  
À terme : introduire un mot-clé `defer` ou `on_exit` qui compile vers `on.exit(..., add = TRUE)`. C'est une amélioration ergonomique importante pour le code de production (fichiers, connexions). À court terme : documenter le pattern `R { on.exit(...) }` comme idiome officiel.

---

#### CONCEPTION-12 · Promotion implicite `int → num` dans `*`, `+`, `-`

**Fréquence** : E01, E09 (E09 considère la strictesse comme un choix délibéré)  
**Observation** : E01 nécessite `from_num(sale$quantity)` pour multiplier un `int` par un `num`. E09 documente que l'absence de coercition entre `int` et `num` est intentionnelle dans les opérateurs arithmétiques symétriques.

**Ce qu'il faut faire** :  
La strictesse sur `*`, `+`, `-` peut être maintenue (c'est un choix cohérent), mais elle doit être documentée explicitement avec la justification et les contournements standards (`from_num`, `as! num`). Un message d'erreur `T042` sur `int * num` devrait citer le contournement.

---

### P2 — Limites documentaires et de packaging

---

#### DOC-01 · `@extern` pour les fonctions R namespace-qualified

**Fréquence** : E01, E12, E14, E20  
**Observation** : `stats::dnorm`, `utils::write.csv`, `base::sd` sont utilisés dans plusieurs exercices mais absents de `std.ty`. La convention de nommage (`write_csv` pour `utils::write.csv`) n'est pas documentée.

---

#### DOC-02 · Collate des fichiers R générés non garanti

**Fréquence** : E01, E20  
**Observation** : l'ordre `typr_registry.R` → `std.R` → `types.R` → `main.R` doit être respecté mais n'est pas imposé par `source()` ni par un `DESCRIPTION` généré. `typr build` ne produit pas de `DESCRIPTION`/`roxygen2` complets.

**Ce qu'il faut faire** :  
Émettre un fichier `_load_all.R` ou un `DESCRIPTION` avec le champ `Collate:` ordonné comme artefact de build standard.

---

#### DOC-03 · `R CMD check` : 5 WARNING sur les artefacts `.uvr` et la documentation du prélude

**Fréquence** : E20  
**Observation** : les fichiers `.uvr` sont inconnus de `R CMD check`, les fonctions du prélude généré n'ont pas de documentation `roxygen2`, et `base::sd` produit un NOTE.

**Ce qu'il faut faire** :  
Ajouter `.uvr` au `.Rbuildignore` généré. Générer des stubs `roxygen2` minimaux pour les fonctions du prélude.

---

#### DOC-04 · Inférence d'élément pour les littéraux de vecteur

**Fréquence** : E01  
**Observation** : `[clamp(1), clamp(2)]` avec `clamp: (int) -> Positive` donne `[2, Positive]` (classe inférée depuis le dernier élément seulement). La preuve de raffinement n'est pas propagée élément par élément.

**Ce qu'il faut faire** :  
L'inférence de type d'un vecteur littéral `[e1, e2, ..., eN]` doit unifier les types de tous les éléments, pas seulement en prendre un. Si tous les éléments ont le même raffinement, le vecteur l'hérite.

---

## Matrice de fréquence des problèmes

| Problème | Exercices touchés | Priorité |
|---|---|---|
| BUG-01 : `int / int → num` absent | E01, E14, E17 | P0 |
| BUG-02 : dispatch interfaces paramétrées | E06, E16 | P0 |
| BUG-03 : unions récursives rejetées | E19 | P0 |
| BUG-04 : `as.Result()` absent du généré | E11 | P0 |
| BUG-05 : `as!` ne pose pas la classe S3 | E01 | P0 |
| BUG-06 : dispatch `Union0` cassé | E01 | P0 |
| BUG-07 : callbacks renommés `.default` | E05 | P0 |
| CONCEPTION-01 : `State<T>` dispatch instable | E10 | P1 |
| CONCEPTION-02 : types fantômes non discriminants | E04 | P1 |
| CONCEPTION-03 : `opaque` scalaire sans classe S3 | E04, E08 | P1 |
| CONCEPTION-04 : longueur vecteur×vecteur non vérifiée | E07 | P1 |
| CONCEPTION-05 : helpers `as.Array0/2` absents de `std.R` | E07 | P1 |
| CONCEPTION-06 : `Result<T>` implémentation incomplète | E03, E11 | P1 |
| CONCEPTION-07 : appel sans argument — dispatch S3 fragile | E13 | P1 |
| CONCEPTION-08 : syntaxe `if` sans parenthèses | E03 | P1 |
| CONCEPTION-09 : friction `@extern` pour noms avec points | E01, E12, E14 | P2 |
| CONCEPTION-10 : `dplyr`/NSE hors du type system | E15 | P2 |
| CONCEPTION-11 : `on.exit` / ressources hors du type system | E12 | P2 |
| CONCEPTION-12 : promotion `int → num` non documentée | E01, E09 | P2 |
| DOC-01 : `@extern` fonctions namespace-qualified | E01, E12, E14, E20 | P2 |
| DOC-02 : collate des fichiers générés | E01, E20 | P2 |
| DOC-03 : `R CMD check` warnings sur artefacts générés | E20 | P2 |
| DOC-04 : inférence de raffinement dans les littéraux vecteur | E01 | P2 |

---

## Observations transversales de philosophie

### La frontière R est à la fois la force et la faiblesse de TypR

Tous les exercices qui « marchent » utilisent `R {}` ou `@extern` à un moment ou un autre. C'est cohérent avec la promesse d'interopérabilité, mais la frontière est actuellement **asymétrique** : entrer dans le monde typé (valider depuis R) est fragile (BUG-05), sortir (appeler R depuis TypR) est fluide. L'améliorer en priorité donnerait à la frontière sa symétrie.

### Le modèle S3 impose des contraintes non documentées

TypR compile vers du S3. Les règles du dispatch S3 (classe du premier argument, convention de nommage `<fonction>.<Classe>`) se font ressentir dans presque tous les bugs de runtime. Les utilisateurs de TypR qui ne connaissent pas S3 ne peuvent pas comprendre pourquoi `revenue(s)` échoue après `as!`. La documentation doit exposer ce modèle de compilation, ou le compilateur doit l'abstraire complètement.

### `int` vs `num` : une décision qui doit être explicitée

TypR distingue `int` et `num` plus strictement que R. C'est un choix défendable (cohérence avec les types machine, erreurs d'arrondi explicites), mais il génère de la friction dans 4 exercices sur 20. La décision doit être documentée avec les contournements standards, et `/` doit au minimum avoir les signatures naturelles.

### Les types fantômes et les génériques sont des promesses non tenues

E04, E06, E16, E19 montrent que les fonctionnalités les plus avancées (types fantômes discriminants, interfaces paramétrées, unions récursives) sont syntaxiquement acceptées mais sémantiquement incomplètes. Cela crée une fausse confiance : l'utilisateur écrit du code valide en apparence, TypR accepte, et l'erreur arrive à l'exécution ou dans le R généré. Les fonctionnalités incomplètes devraient soit émettre un avertissement explicite (`W: not yet fully implemented`), soit être refusées avec un message d'erreur clair.

### La vectorisation automatique est la promesse la plus aboutie

E07, E16, E18 montrent que la levée automatique des opérations scalaires sur des vecteurs est le point le plus convaincant de TypR : on écrit `+` sur `Interval` et cela marche sur `[Interval]` sans boucle. C'est visible, utile et robuste dans le cas vecteur+scalaire. Le seul point à corriger est le cas vecteur+vecteur de tailles différentes (CONCEPTION-04).

---

## Résumé exécutif — Ce qui doit être corrigé en premier

1. **`int / int → num`** : une ligne dans `std.ty` suffit, impact sur E14, E17 et tous les futurs exercices statistiques.
2. **`as!` + classe S3** : corriger `validate_<T>` pour poser la classe. Impact immédiat sur toute la frontière R → TypR.
3. **Callbacks renommés `.default`** : corriger le transpileur pour ne pas suffixer les paramètres de type fonction. Impact sur toute composition fonctionnelle (E05).
4. **`as.Result()` absent** : générer les constructeurs pour les unions génériques. Impact sur E11 et toute gestion d'erreur typée.
5. **Dispatch `Union0`** : corriger l'émission de classe pour les unions littérales. Impact sur E01 et tout constructeur à premier paramètre d'union.
6. **Interfaces paramétrées (`__RIGID_0`)** : résoudre les bounds avant la recherche de signature. C'est le fix le plus complexe mais le plus structurant pour la promesse du polymorphisme ad hoc.
7. **Unions récursives** : autoriser les références récursives dans les unions. Débloque E19 et toute modélisation de données arborescentes.
