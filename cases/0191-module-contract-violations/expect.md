# a module contract reports T065, T066 and T068 at the promise

Same contract as case 0190. `TypR/coords.ty` defines `origin` without `@pub` and no `shift`;
`TypR/circle.ty` defines `make` with an extra parameter.

Expected, each at the promise in `spec/`: `T068` for `coords::origin` (promised, not public),
`T065` for `coords::shift` (not defined), `T066` for `circle::make` (another type). The
contract's test, which calls `coords::shift`, is also reported as calling an undefined function.

Where: `conformance::verify_modules`.
