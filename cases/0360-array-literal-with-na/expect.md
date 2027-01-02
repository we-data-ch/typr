# array-literal-with-na

## Ce qui DEVRAIT se passer

RFC 0054 : un littéral qui contient `na` est un vecteur R nu, de type `T | na` par élément. `[na, na]` aussi.
