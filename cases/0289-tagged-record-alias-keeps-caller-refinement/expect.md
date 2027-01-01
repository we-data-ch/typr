# a tagged record alias hands back the caller's refinement after the body broke it

## Ce qui DEVRAIT se passer

`break_it` écrit `-1` dans `x`, ce que `Point` autorise. Le résultat ne peut donc plus promettre
`x: Positive` : `let r: Safe <- break_it(a)` doit être refusé.

Aujourd'hui le programme passe : trou de sûreté. La même fonction écrite avec
`list{x: int}` est correctement refusée (`x` revient à `int`, voir `0137`).

## Localisation

`bind_ids` (`type_checking/signature_normalization.rs`) n'appelle `generalize_to_bound` que si
`is_bare_record(bound)`. Une borne `Type::Alias` qui se réduit à un record passe par `generalize()`,
qui garde les raffinements de l'appelant.
