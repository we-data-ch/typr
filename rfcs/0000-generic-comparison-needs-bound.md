- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** working tree (branch `project-contracts`), not released
- **Start date:** 2026-12-29

# Comparing generic values needs a bound

## Summary

`==`, `!=`, `<`, `<=`, `>` and `>=` on a value of a generic type are accepted only when its bound declares that operator. Two different literals of the same base type can be compared.

## Motivation

```typr
let smaller <- fn(a: T, b: T): bool { a < b };   # accepted
smaller(Pt:{ x = 1 }, Pt:{ x = 2 });             # stops in R
```

Arithmetic on the same `T` is already refused (cases/0246). Separately, `"a" == "b"` and `true == false` were refused (cases/0247).

## Guide-level explanation

```typr
type Lt <- interface { `<`: (Self, Self) -> bool };
let smaller <- fn(a: Lt@A, b: Lt@A): bool { a < b };
smaller(1, 2);
```

Each operator is declared on its own: a bound with `<` does not give `>`. A vector of generic values follows the same rule. A comparison with `null` or `NA` is not concerned.

## Reference-level explanation

- A generic operand, or a vector or union holding one, needs a bound that declares the operator, alone or as a member of `&`. A data frame bound keeps R's comparison. A record bound does not give a comparison.
- Operands are generalized before being compared: a literal has the type of its base type.
- Emitted R: unchanged.
- Error: ``Operator `>` is not defined``.

## Drawbacks

Breaking: a generic function that compares its arguments stops compiling, even when every call passes integers. Each operator used needs its own declaration.

## Rationale and alternatives

Reporting the error at the call would keep such functions valid, but the signature would not say what the function needs, unlike for arithmetic. The maintainer chose the body on 2026-12-29.
