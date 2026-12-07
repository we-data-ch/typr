# a promise is met whatever the definition names its parameters

`spec/d.spec.ty` promises `@distance: (Meters, Meters) -> int;`; `TypR/main.ty` defines
`distance <- fn(x: Meters, y: Meters): int`. A signature names no parameter: they are numbered
`a`, `b`, … when it is parsed. Conformance compared the whole function type, names included, and
reported `T066` ("Promised fn(a: Meters, b: Meters) -> int, defined as fn(x: Meters, y: Meters)
-> int").

Expected: `typr check` passes. Parameter types and the return type are compared exactly
(decision 0033); parameter names are not.

Where: `conformance::same_signature`, used by `verify` for top-level and module promises.
