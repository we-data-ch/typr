# literal-misses-literal-union-method

## Ce qui DEVRAIT se passer

`desc("green")` est accepté par le typage et doit afficher `green`.

Aujourd'hui la méthode s'appelle `desc.Color`, mais un littéral ne porte que la classe `character`. L'appel ne marche que si la valeur est passée par `let col: Color <- …`.
