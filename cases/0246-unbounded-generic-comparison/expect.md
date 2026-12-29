# Comparing two values of an unbounded generic is refused

`fn(a: T, b: T): bool { a < b }` is accepted for every `T`. Called with two records that have no `<`, it stops in R with "comparison of these types is not implemented". Arithmetic is already strict: `a + b` on the same `T` is refused. Case 0240 closed the same hole for operands whose type is known.

## What should happen

A type error, and nothing runs. The strict rule reports it in the body, since nothing says that `T` has a `<`. The function then asks for it with an interface:

```typr
type Lt <- interface { `<`: (Self, Self) -> bool };
let smaller <- fn(a: Lt@A, b: Lt@A): bool { a < b };
```

Reporting it at the call instead would keep `smaller(1, 2)` valid without a bound. This changes which programs compile, so the maintainer has to choose. The oracle accepts both.

## Where

`typing_comparison` in `crates/typr-core/src/processes/type_checking/mod.rs`: two operands of the same generic are comparable. `needs_comparison_definition` does not cover `Type::Generic`; a rigid bounded by an interface that has the operator must stay accepted (cases 0239 and 0240).
