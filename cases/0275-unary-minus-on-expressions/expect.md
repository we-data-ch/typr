# unary-minus-on-expressions

## Ce qui DEVRAIT se passer

`-` s'applique à n'importe quelle expression numérique, pas seulement à un littéral. Avant le
correctif, seuls `-2` et `-2.0` étaient reconnus (signe absorbé par `integer`/`number`) :
`-(x1 + x2)`, `-x` et `-f(x)` faisaient échouer le parsing de toute l'instruction.

- Priorité comme en R : plus fort que `* / + -` et `|>`, plus faible que `$`, `::` et `.`.
  `-n:2` se lit `(-n):2`.
- Le type numérique de l'opérande est conservé (élément par élément sur un vecteur), sans sa
  valeur ni son raffinement.
- `v[-n]` compte depuis la fin, comme `v[-1]`.

## Localisation

`neg_exp` et `negated_variable` (`processes/parsing/elements.rs`), `typing_neg`
(`processes/type_checking/mod.rs`), `Lang::Neg` (`components/language/mod.rs`).
