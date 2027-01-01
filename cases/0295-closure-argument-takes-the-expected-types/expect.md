RFC 0051 (operator interfaces): when an expected function type is known, its parameter types are used first. `on_dog({ ball(a) })`, where `on_dog` expects `(Dog) -> int` and `ball` has one implementation for `Cat` and one for `Dog`, is accepted: the body is typed with `a: Dog`. It used to be rejected as `(T0) -> any`.

The call must also run. `on_dog` dispatches on the class `FunctionN` of its first argument, and a closure has no class of its own, so the call emits `|> as.FunctionN()`. Without it, `UseMethod` found no method, even for an annotated closure.
