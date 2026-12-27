# any-needs-turbofish

`f(v)` with `v: Any` is refused (T080). `f<int>(v)` is accepted, and the generated R tests the value
before the call, in every build and not only under `--checked`. A vector of `Any` is lifted the
same way, each element being tested. Prints 5, then `2 3`, then stops on the character.
