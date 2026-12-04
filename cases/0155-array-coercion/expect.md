# array-coercion

## Ce qui DEVRAIT se passer

Coercing an integer array converts each element into an atomic integer vector.
An empty array remains empty and list input is converted element by element.
A bad element reports its array index, and the registry includes the array element type.
