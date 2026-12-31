# call-array-of-functions-no-lift

## Ce qui DEVRAIT se passer

`rfcs/0000-call-array-of-functions.md`, règle 3 : `fs([1, 2, 3])` avec `f1, f2 : (int) -> int` est
une erreur (T088). Le « zip » et le « produit » sont deux lectures raisonnables, aucune ne doit
être choisie en silence.
