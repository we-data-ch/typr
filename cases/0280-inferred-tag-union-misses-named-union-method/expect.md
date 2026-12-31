# inferred-tag-union-misses-named-union-method

## Ce qui DEVRAIT se passer

`x` a le type inféré `.Circle(int) | .Sq(int)`, accepté partout où `Shape` est attendu. `f(x)` doit
donc s'exécuter et afficher `1`.

Aujourd'hui le code passe le typage, puis R s'arrête :

```
pas de méthode pour 'f' applicable pour un objet de classe "c('Circle', 'Union0', 'Tag', 'list')"
```

La valeur porte la classe générée `Union0`, et `f` n'a de méthode que pour `Shape`.

Lié à `rfcs/0000-arrays-of-tags.md`, qui infère aussi des unions de tags.
