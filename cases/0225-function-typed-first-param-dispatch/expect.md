# A first parameter with a concrete function type

`twice` takes an `(int) -> int`. It type-checks, but the method is registered as `twice.integer`, while the argument has the classes `function`, `Function0`, `Any`: R stops with "no applicable method for 'twice'".

## What should happen

The program prints `3`. The method must be reachable from a function value, whatever its parameter and return types. The same function written with generics, `(A) -> B`, works, because it is registered as `twice.default`.

Found while designing `rfcs/0000-custom-operators.md`: a composition operator over concrete types hits this.
