Je trouve que ces décisions forment un ensemble particulièrement cohérent. Tu ne crées pas simplement un raccourci syntaxique pour les fonctions : tu introduis une convention qui encourage les fonctions courtes, la composition et une meilleure qualité de nommage.

Je te propose de formaliser cela sous la forme d'un petit RFC de conception pour TypR.

# RFC — Closures implicites et composition fonctionnelle

(Proposition de conception) (TypR)

## 1\. Objectifs

Introduire une syntaxe de closure concise permettant de définir des fonctions anonymes avec inférence automatique des paramètres et des contraintes de types.

Les objectifs sont \:

- Réduire la verbosité des fonctions simples.
- Exploiter l'inférence de types existante.
- Encourager les fonctions à responsabilité unique.
- Favoriser la composition fonctionnelle.
- Conserver la capture des variables externes.
- Éviter les ambiguïtés entre paramètres implicites et variables capturées.

## 2\. Les trois formes de définition

TypR proposera trois niveaux de déclaration.

### 2.1. Closures implicites

Syntaxe \:

```r
let add <- { a + b };
let square <- { a * a };
let is_positive <- { a > 0 };
```



Règles \:

- Les identifiants composés d'une seule lettre minuscule de `a` à `z` sont réservés aux paramètres implicites.
- Les paramètres sont ordonnés alphabétiquement.
- Leur type est automatiquement inféré.
- Le type de retour est automatiquement inféré.
- Les contraintes d'interfaces sont déduites des opérations utilisées.

Exemple \:

```r
let add <- { a + b };
```



Signature conceptuelle \:

```r
(a: T, b: T) -> T
where T: Add
```



### 2.2. Closures explicites

Syntaxe \:

```r
let add <- \(a, b) a + b;
let multiply <- \(left: int, right: int) left * right;
```



Règles \:

- Les paramètres sont explicitement déclarés.
- Les annotations de types sont autorisées.
- Les annotations peuvent être partielles si le système d'inférence le permet.
- Le type de retour est inféré par défaut.
- Le corps contient exactement une expression.

Exemple \:

```r
let calculate <- \(value: int) value * 2;
```



Cette forme est privilégiée lorsque le développeur souhaite contrôler les noms des paramètres ou préciser les types.

### 2.3. Fonctions nommées classiques

Syntaxe \:

```r
let calculate <- fn(value: int, factor: int): int {
    value * factor
};
```



Cette forme reste disponible pour les définitions qui nécessitent une déclaration complète et explicite.

Elle constitue la forme la plus descriptive du langage.

## 3\. Réservation des lettres alphabétiques

C'est une décision importante de ton design.

Les identifiants suivants sont exclusivement réservés aux paramètres implicites \:

```plaintext
a b c d e f g h i j k l m
n o p q r s t u v w x y z
```



Ils ne peuvent donc pas être utilisés comme noms de variables ordinaires.

Exemple \:

```r
let threshold <- 10;

let is_valid <- {
    threshold > a
};
```



Signature conceptuelle \:

```r
(a: T) -> bool
```



La variable `threshold` est capturée depuis l'environnement extérieur.

**Conséquence \:** les variables capturées doivent toujours avoir des noms descriptifs.

Cette convention permet de distinguer immédiatement les paramètres implicites des variables externes.

## 4\. Capture des variables externes

Les closures implicites et explicites conservent les mécanismes habituels de capture des closures.

Exemple \:

```r
let minimum_age <- 18;

let is_adult <- {
    a >= minimum_age
};
```



Le compilateur doit distinguer \:

| Identifiant | Traitement |
|--------|--------|
| `a` | Paramètre implicite |
| `minimum_age` | Variable capturée |

La capture ne doit pas modifier l'ordre des paramètres ni leur inférence.

Les règles de capture (valeur ou référence) restent celles définies par le modèle d'exécution de TypR.

## 5\. Une seule expression par closure

(Règle syntaxique fondamentale)

Une closure ne peut contenir qu'une seule expression.

Exemples valides \:

```r
let double <- { a * 2 };

let normalize <- {
    trim(tolower(a))
};

let calculate <- {
    sqrt(abs(a))
};
```



Exemples invalides \:

```r
let calculate <- {
    result <- a + b;
    result * 2
};
```



Il n'est pas possible d'introduire plusieurs instructions, des déclarations locales ou des blocs conditionnels indépendants dans le corps.

En revanche, les expressions composées restent autorisées \:

```r
let calculate <- {
    if a > 0 then a * 2 else 0
};
```



Sous réserve de la syntaxe conditionnelle déjà définie dans TypR.

### Pourquoi cette restriction ?

Elle encourage \:

- La décomposition des traitements.
- La réutilisation des petites fonctions.
- La composition fonctionnelle.
- Une meilleure lisibilité des expressions.
- Une analyse statique plus simple.

Une closure doit représenter une transformation ou une opération, pas un petit programme impératif.

## 6\. Composition des closures

La composition devient particulièrement importante avec cette restriction.

Par exemple \:

```r
let normalize <- trim >> tolower;

let process <- {
    a
        |> trim
        |> tolower
};
```



Ou avec des fonctions intermédiaires \:

```r
let double <- { a * 2 };
let increment <- { a + 1 };

let transform <- double >> increment;
```



Cela permet de construire des traitements complexes à partir de fonctions élémentaires.

La restriction à une seule expression ne limite donc pas la puissance du langage : elle encourage une autre manière de construire les traitements.

## 7\. Règles d'inférence

Le compilateur devra appliquer les étapes suivantes \:

1. Identifier les paramètres implicites dans l'expression.
2. Déterminer leur ordre alphabétique.
3. Identifier les variables libres restantes.
4. Résoudre ces variables libres comme des captures de l'environnement.
5. Inférer les types des paramètres.
6. Inférer le type de retour.
7. Déduire les contraintes d'interfaces nécessaires.
8. Construire le type de fonction final.

Exemple \:

```r
let limit <- 100;

let validate <- {
    a > 0 && a < limit
};
```



Signature conceptuelle \:

```r
(a: T) -> bool
where T: Comparable
```



La contrainte exacte dépendra des interfaces et des types numériques impliqués dans les opérations.

## 8\. Cas limites et décisions à prévoir

Quelques points méritent une spécification supplémentaire avant l'implémentation.

| Sujet | Proposition |
|--------|--------|
| Paramètres implicites non contigus | Autoriser `{ a + c }`, avec deux paramètres : `a`, `c` |
| Paramètres répétés | `{ a + a }` produit un seul paramètre |
| Lettres majuscules | Non réservées |
| Variables externes | Capture normale |
| Annotations dans closures implicites | Interdites |
| Annotations dans closures explicites | Autorisées |
| Plusieurs expressions | Interdites |
| Expressions imbriquées | Autorisées |
| Paramètres inutilisés | Déterminer l'arité à partir des identifiants utilisés |

Un point particulièrement important : les identifiants `a` à `z` devraient être réservés lexicalement dans tout TypR, pas seulement dans les closures. Cela évite qu'une même expression change de signification selon le contexte.

---

## 9\. Architecture d'implémentation proposée

Je recommande de traiter cette fonctionnalité comme une transformation syntaxique précoce, avant le type checking.

Closure sourceParserAST: ClosureIdentify implicit parametersSort parametersalphabeticallyResolve external capturesBuild normalized functionASTType inferenceInterface constraintresolutionFinal typed functionR transpilation



Je privilégierais un AST normalisé : une fois la phase de résolution terminée, les closures implicites et explicites sont représentées par la même structure interne.

Cela évite de multiplier les cas particuliers dans le type checker et le transpileur.

## 10\. Critères d'acceptation

La fonctionnalité sera considérée comme implémentée lorsque \:

- [ ] Les closures implicites reconnaissent les paramètres `a` à `z`\.
- [ ] Les paramètres sont ordonnés alphabétiquement.
- [ ] Les types sont inférés correctement.
- [ ] Les contraintes d'interfaces sont correctement déduites.
- [ ] Les variables externes sont capturées.
- [ ] Les closures explicites acceptent les annotations.
- [ ] Les closures ne contiennent qu'une expression.
- [ ] Les closures sont des fonctions de première classe.
- [ ] La composition fonctionne avec les closures implicites et explicites.
- [ ] La transpilation R conserve la sémantique des captures et des appels.

---

## Ma recommandation finale : trois décisions à verrouiller

Il reste trois subtilités que je traiterais avant de commencer le développement.

**1\. Réservation des lettres \:** je recommande de réserver `a` à `z` dans tout le langage, y compris hors des closures. C'est plus cohérent, mais c'est une contrainte importante pour les utilisateurs.

**2\. Paramètres non contigus \:** `{ a + c }` devrait-il produire `(a, c)`, ou imposer la présence de `b` ? Je recommande la première solution.

**3\. Expressions imbriquées \:** je recommande d'autoriser librement les expressions imbriquées, y compris les closures, tant que chaque closure respecte elle-même la règle d'une seule expression.

**Un dernier point architectural \:** je garderais cette fonctionnalité indépendante du mécanisme de composition `>>` et du pipe `|>`\. Les closures doivent être utilisables partout où une fonction est attendue, et pas uniquement dans les pipelines.

Cela donnerait à TypR une syntaxe concise tout en conservant une architecture de typage relativement uniforme.
