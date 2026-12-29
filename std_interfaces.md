## A. Interfaces fondamentales

Ce sont les interfaces qui peuvent avoir une utilité quasiment universelle dans TypR.

| Interface proposée | Description | Sources d'inspiration |
|---|---|---|
| `Eq` | Égalité entre deux valeurs. | C#, Rust, Haskell |
| `PartialEq` | Égalité potentiellement partielle. | Rust |
| `Ord` | Ordre total. | Rust, Haskell |
| `PartialOrd` | Ordre partiel. | Rust |
| `Hash` | Calcul d'empreinte. | Rust |
| `Default` | Valeur par défaut. | Rust |
| `Clone` | Duplication explicite. | Rust |
| `Display` | Représentation textuelle. | C#, Rust, Haskell |
| `Parse` | Conversion depuis une représentation textuelle. | C#, Haskell |
| `From` | Conversion garantie. | Rust |
| `TryFrom` | Conversion susceptible d'échouer. | Rust |
| `Iterator` | Parcours séquentiel. | C#, Rust |
| `IntoIterator` | Transformation en itérateur. | Rust |
| `Foldable` | Réduction d'une structure. | Haskell |
| `Monoid` | Opération associative et élément neutre. | Haskell |

Je commencerais par celles-ci.

Elles permettraient notamment d'améliorer la généricité des fonctions de TypR.

## B. Interfaces numériques et statistiques

C'est probablement là que TypR pourrait apporter une vraie valeur ajoutée aux développeurs R.

Je proposerais de reprendre l'approche de Haskell et de C# en séparant les capacités numériques.

| Interface proposée | Fonctionnalités |
|---|---|
| `Additive` | Addition et soustraction. |
| `Multiplicative` | Multiplication. |
| `Signed` | Valeur absolue, signe et négation. |
| `Integral` | Opérations sur les entiers. |
| `Fractional` | Division et inversion. |
| `Real` | Nombres réels et comparaisons. |
| `Floating` | Fonctions mathématiques avancées. |
| `Complex` | Opérations sur les nombres complexes. |
| `Transcendental` | Fonctions exponentielles, logarithmiques et trigonométriques. |
| `Numeric` | Abstraction générale des valeurs numériques. |

Je ferais particulièrement attention à ne pas créer une interface `Numeric` qui impose systématiquement toutes les opérations.

Une matrice, par exemple, peut avoir des comportements numériques différents d'un scalaire.

Autre point : une interface `Ord` ne doit pas être imposée à tous les types numériques. Les nombres complexes, les NaN et les valeurs manquantes nécessitent des sémantiques spécifiques.

### Une interface intéressante : OnlineAccumulator

Je trouve qu'il serait pertinent d'ajouter une abstraction permettant de calculer des statistiques progressivement.

Prenons une moyenne.

Au lieu de devoir conserver toutes les observations, un accumulateur pourrait mettre à jour son état à chaque nouvelle observation.

Conceptuellement :

```text
interface OnlineStatistic<T, State> {
    update(state, observation) -> State
    merge(state1, state2) -> State
    finalize(state) -> Result
}
```

Cela pourrait servir pour :

- moyenne ;
- variance ;
- écart-type ;
- covariance ;
- corrélation ;
- comptage ;
- agrégations pondérées.

La méthode `merge` est particulièrement intéressante : elle permet de fusionner deux calculs partiels.

C'est une excellente base pour des algorithmes travaillant sur des données volumineuses, en streaming ou distribuées.

## C. Interfaces pour les structures de données

Je pense qu'il serait également pertinent de créer des interfaces qui décrivent la nature des données manipulées.

| Interface proposée | Fonctionnalité |
|---|---|
| `Iterable<T>` | Structure parcourable. |
| `Collection<T>` | Collection d'éléments. |
| `Sequence<T>` | Séquence ordonnée. |
| `Indexed<T>` | Accès par index. |
| `VectorLike<T>` | Structure vectorielle. |
| `MatrixLike<T>` | Structure matricielle. |
| `Tabular` | Structure tabulaire. |
| `Columnar` | Structure organisée en colonnes. |
| `Broadcastable<T>` | Possibilité de participer à des opérations de broadcasting. |

Je trouve notamment `Tabular` et `Columnar` intéressantes pour TypR.

L'objectif serait de permettre à différentes structures de données de partager les mêmes fonctionnalités :

```text
data.frame
tibble
Arrow Table
DuckDB relation
```

On pourrait ainsi écrire des fonctions qui travaillent sur une abstraction tabulaire plutôt que de dépendre exclusivement d'un type concret.

C'est particulièrement intéressant pour l'interopérabilité avec l'écosystème R. 

Il faudrait toutefois distinguer les capacités réellement disponibles : une table Arrow et une table DuckDB ne permettent pas nécessairement les mêmes opérations qu'un data.frame matérialisé en mémoire.

## D. Interfaces pour le Machine Learning

Je ne mettrais pas nécessairement ces interfaces directement dans le noyau de la bibliothèque standard.

Je les verrais plutôt dans un module TypR dédié au ML.

Voici celles que je trouve intéressantes :

| Interface | Fonctionnalité |
|---|---|
| `TensorLike<T>` | Structure multidimensionnelle typée. |
| `Differentiable` | Capacité à calculer des gradients. |
| `Predictor<X,Y>` | Produire des prédictions. |
| `Estimator<X,Y>` | Apprendre un modèle à partir de données. |
| `Transformer<X,Y>` | Transformer des données. |
| `Classifier<X,Y>` | Effectuer une classification. |
| `Regressor<X,Y>` | Effectuer une régression. |
| `Clusterer<X>` | Effectuer un clustering. |
| `Distribution<T>` | Représenter une distribution statistique. |
| `Sampler<T>` | Produire des échantillons aléatoires. |

### Distribution

Celle-ci mérite une attention particulière.

On pourrait définir :

```text
interface Distribution<T> {
    pdf(x: T) -> double
    cdf(x: T) -> double
    quantile(p: double) -> T
    sample(n: int) -> Vector<T>
}
```

Il faudrait naturellement distinguer les distributions discrètes et continues : `pdf` n'a pas exactement la même sémantique dans les deux cas. On pourrait donc avoir deux interfaces spécialisées.

Avec une telle abstraction, plusieurs distributions pourraient exposer une API commune :

```r
normal_distribution
binomial_distribution
poisson_distribution
uniform_distribution
```

Cela faciliterait la création d'algorithmes statistiques génériques.

### Estimator et Transformer

Je trouve également intéressant de reprendre certains concepts de scikit-learn.

Par exemple :

```text
interface Transformer<X, Y> {
    fit(x: X)
    transform(x: X) -> Y
}
```

Et :

```text
interface Estimator<X, Y> {
    fit(x: X, y: Y)
    predict(x: X) -> Y
}
```

On pourrait ensuite composer plusieurs transformations et modèles dans un pipeline.

C'est une abstraction suffisamment générale pour être utilisée dans différents algorithmes.

---

# 6. Comment organiser ces interfaces dans TypR ?

Je te propose une organisation en plusieurs modules.

| Module | Interfaces |
|---|---|
| `core::cmp` | Eq, PartialEq, Ord, PartialOrd, Hash |
| `core::convert` | From, Into, TryFrom, TryInto |
| `core::fmt` | Display, Debug, Format, Parse |
| `core::ops` | Add, Sub, Mul, Div, Neg, Index |
| `core::iter` | Iterator, IntoIterator, Foldable, Traversable |
| `core::default` | Default, Clone |
| `core::numeric` | Numeric, Integral, Real, Fractional, Floating |
| `core::algebra` | Semigroup, Monoid, AdditiveIdentity, MultiplicativeIdentity |
| `data::structures` | VectorLike, MatrixLike, Tabular, Columnar |
| `stats` | Distribution, Sampler, OnlineStatistic |
| `ml` | TensorLike, Estimator, Transformer, Predictor |

Je ferais également attention à la relation entre les interfaces.

Par exemple :

```text
Eq
 |
 +-- PartialOrd
       |
       +-- Ord
```

Ou encore :

```text
Semigroup
    |
    +-- Monoid
```

Et :

```text
Functor
   |
   +-- Applicative
          |
          +-- Monad
```

Cela permettrait de réutiliser les capacités héritées sans redéfinir les mêmes fonctionnalités partout.

Une dernière recommandation : les interfaces devraient pouvoir exprimer des relations entre plusieurs types, et pas uniquement entre un type et lui-même.

Par exemple :

```text
Add<Other, Output>
```

Cela permettrait de représenter :

```text
int + double -> double
Matrix + Matrix -> Matrix
Vector + Scalar -> Vector
```

C'est une fonctionnalité que Rust et C# ont particulièrement bien exploitée.

---

# 7. Mes recommandations : les priorités pour TypR

Si je devais sélectionner les interfaces à implémenter, je procéderais ainsi.

| Priorité | Interfaces | Intérêt |
|---|---|---|
| P0 | Eq, PartialOrd, Ord | Cohérence des comparaisons et du tri. |
| P0 | Add, Sub, Mul, Div, Neg | Opérations génériques. |
| P0 | From, TryFrom | Conversion et validation. |
| P0 | Default, Clone | Manipulation générique des objets. |
| P0 | Display, Debug | Représentation et débogage. |
| P0 | Iterator, IntoIterator | Manipulation des séquences. |
| P1 | Semigroup, Monoid | Agrégations et calculs parallèles. |
| P1 | Foldable, Traversable | Réductions et transformations génériques. |
| P1 | Integral, Real, Fractional, Floating | Algorithmes numériques génériques. |
| P1 | Hash | Indexation, regroupements et caches. |
| P1 | VectorLike, MatrixLike | Abstraction des structures numériques. |
| P1 | Tabular, Columnar | Interopérabilité entre structures tabulaires. |
| P2 | Distribution, Sampler | Algorithmes statistiques génériques. |
| P2 | OnlineStatistic | Statistiques incrémentales. |
| P2 | TensorLike, Differentiable | Calcul numérique avancé et ML. |
| P2 | Estimator, Transformer, Predictor | Architecture des pipelines ML. |

## 8. Trois points auxquels je ferais particulièrement attention

**1. Les interfaces devraient définir des contrats mathématiques.**

Une interface `Monoid` ne devrait pas simplement définir deux méthodes.

Elle devrait également documenter les lois attendues, notamment l'associativité et l'existence d'un élément neutre.

De même, `Functor` doit respecter les lois d'identité et de composition. Le compilateur peut vérifier la présence des méthodes, mais pas garantir automatiquement toutes ces propriétés. Il faudrait donc envisager des tests de propriétés générés automatiquement.

**2. Ne pas confondre les capacités scalaires et vectorielles.**

C'est particulièrement important pour TypR.

Par exemple, `Add` peut décrire l'addition entre deux nombres scalaires, tandis que `VectorLike` décrit une structure pouvant participer à des opérations vectorielles.

Ton mécanisme de vectorisation par lifting pourrait alors exploiter ces différentes interfaces sans les confondre.

**3. Ne pas mettre toutes les abstractions dans la bibliothèque standard.**

Je placerais les interfaces générales et algébriques dans `core`.

Les abstractions statistiques et ML pourraient être organisées dans des modules spécialisés.

Cela permettrait de garder un noyau relativement léger tout en offrant une architecture extensible.

---

## Conclusion

Il y a trois idées que je retiendrais particulièrement de cette recherche :

- **C# :** la granularité des interfaces numériques et la possibilité de définir des opérateurs génériques.
- **Rust :** la composition des traits, les conversions explicites et le système d'itérateurs.
- **Haskell :** les structures algébriques (`Semigroup`, `Monoid`), les transformations (`Functor`, `Foldable`) et la hiérarchie des classes numériques.

Pour TypR, je pense que la combinaison des trois philosophies serait particulièrement intéressante.

Ma recommandation serait de privilégier une architecture dans laquelle les interfaces expriment des capacités indépendantes, composables et documentées par des lois.

Cela permettrait notamment de créer des algorithmes statistiques et numériques qui fonctionnent indifféremment avec plusieurs types, sans multiplier les spécialisations.

Et surtout, cela pourrait devenir un véritable avantage de TypR dans l'écosystème R : proposer une abstraction commune pour les vecteurs, matrices, structures tabulaires, distributions et modèles, tout en conservant la possibilité de s'appuyer sur les implémentations existantes de R. 

### Documentation de référence

Les principales documentations officielles consultées :

- [C# – Generic Math](https://learn.microsoft.com/en-us/dotnet/standard/generics/math)
- [C# – Collections](https://learn.microsoft.com/en-us/dotnet/standard/collections/)
- [Rust – Standard Library](https://doc.rust-lang.org/std/)
- [Rust – Traits](https://doc.rust-lang.org/book/ch10-02-traits.html)
- [Haskell – Prelude](https://ghc.gitlab.haskell.org/ghc/doc/libraries/base-4.22.0.0-inplace/Prelude.html)
- [Haskell – Base Library](https://ghc.gitlab.haskell.org/ghc/doc/libraries/base-4.22.0.0-inplace/index.html)
