**Règle transversale :** tout chevauchement est refusé à la déclaration, sauf si l'un des cas est strictement plus spécifique que l'autre.

## Surcharge
| Croisement | Décision |
|---|---|
| × lifting | `f(num)` et `f([n, num])` se chevauchent : la règle transversale s'applique et le dispatch est résolu avant la monomorphisation |
| × monde ouvert | Règle d'orphelin à la Rust entre packages TypR ; les méthodes S3 externes sont traitées comme `any`, avec warning |
| × application partielle | Si le premier paramètre est ouvert, le type est inféré du contexte (ex. `map`), sinon turbofish exigé |
| × union | Appel sur `int \| char` avec deux surcharges séparées refusé ; le compilateur propose une surcharge sur l'union |
| × union de records | Refusé si les records se chevauchent sans tags (ex. `{a: int} \| {b: char}`) |
| × `any` | Turbofish obligatoire, avec test à l'exécution dans le R généré |

## Lifting
| Croisement | Décision |
|---|---|
| × union | Un vecteur de `int \| NA` est un `[n, int \| NA]`, pas une union de vecteurs |
| × NA | Appliquer une fonction sur `int` à `[n, int \| NA]` est refusé ; pas de cas magique, la propagation passe par des fonctions ordinaires |
| × interfaces | Ne compte jamais pour satisfaire une interface |
| × records | N'entre pas dans les champs ; s'applique seulement à un vecteur de records |
| × DataFrame | Pas de lifting ligne par ligne par défaut |
| × `any` | Jamais implicite : turbofish et test à l'exécution |
| × application partielle | Seulement une fois tous les arguments fournis |
| × UFCS | Même priorité : concret d'abord, puis lifting |

## Unions, records et interfaces
| Croisement | Décision |
|---|---|
| Union × interfaces | Satisfaite si tous les membres l'implémentent, sauf si `Self` apparaît plusieurs fois en entrée |
| Union × dispatch | Le compilateur génère le test de type, sans passer par `UseMethod` |
| Union × records ouverts | Union ensembliste, qui peut s'écraser ; tags pour les types somme |
| Intersection × records | Refusée si un champ devient vide (ex. `{a: int} & {a: char}`) |
| UFCS × records | `.` appelle une fonction, `$` lit un champ (transpilé en `x[["champ", exact = TRUE]]`) |
| Conservation du type × records ouverts | Seulement si la valeur rendue dérive de l'argument |
| Blanket × blanket | Règle transversale |
| Embedding × blanket | Seules les méthodes concrètes sont promues ; l'embedding passe en dernier et toute collision est signalée |

## Ce qui reste fragile
1. **Surcharge × lifting n'est pas vraiment tranché.** Si un scalaire est un `[1, num]`, alors `num` est strictement plus spécifique que `[n, num]`, et ta règle *accepte* la paire. Or, en R, les deux ont la même classe : S3 ne peut pas les distinguer. Il faut donc soit la refuser explicitement, soit résoudre l'appel statiquement.
2. **Les dimensions manquent.** Tu avais choisi en septembre un broadcasting strict « 1 ou n », mais il reste la longueur 0 et le statut exact de `[1, int]`.
3. **`mut` manque aussi**, surtout face aux records ouverts et à la conservation du type.
4. **`5 / 2` reste ouvert**, puisque `int` et `num` sont disjoints.

Je commencerais par le point 1, car la réponse dépend du statut de `[1, int]` et débloque une partie du point 2. Tu préfères refuser la paire ou la résoudre statiquement ?

Sources : [Identifier les edge cases entre 9 fonctionnalités](https://claude.ai/chat/1081d50f-ea96-3a4c-a726-25d07191c7a4), [Reprendre le croisement des fonctionnalités de Typer](https://claude.ai/chat/74c3561e-da97-3a4b-b8ae-a59be6d2a85c), [Redécouvrir l'élégance expressive de TypR](https://claude.ai/chat/120406a1-32f5-475e-ab13-1b1e659c63df)
