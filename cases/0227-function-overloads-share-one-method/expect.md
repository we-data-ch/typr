# Two overloads on function types are refused

S3 dispatches on the class of the first argument, and every function has the class `function`: the two `pick` compile to the same R method. The second definition used to replace the first, so the type checker accepted `pick(half)` through the `Option` overload while R silently ran the array one.

## What should happen

The second declaration is refused with T077, like any two overloads that share an S3 method: the function that was type-checked never differs from the one that runs.

Found while designing `rfcs/0000-custom-operators.md`: a project can have only one Kleisli operator.
