# A parameter typed by a function alias cannot be called

With `type Fun <- (int) -> int;`, calling a parameter `f: Fun` is refused with "Function f not defined in this scope". The same function with the type written out, `f: (int) -> int`, works (case 0225).

## What should happen

The program prints `3`: an alias of a function type is callable like the type it names.
