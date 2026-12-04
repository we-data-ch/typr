# coerce-refined-alias

## Ce qui DEVRAIT se passer

The generated `coerce_Profile` converts `age` and array elements whose type
is the `Age` alias of `int & (>= 0)`. A fractional integer coercion reports
`typr_cannot_convert_error` at path `age`.
