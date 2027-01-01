# a bare interface inside an array parameter loses the caller's type

## Ce qui DEVRAIT se passer

Un `Lovable` nu est un raccourci de `Lovable@Lovable` (`rfcs/0034-interface-bound-generics.md`).
`first([cat, cat])` doit donc rendre un `Cat`, comme avec `[Lovable@A]` / `Lovable@A`, déjà accepté.

Aujourd'hui le résultat est un `Lovable`.

## Localisation

`instantiate_at_call` (`type_checking/signature_normalization.rs`) sort en `NotBounded` quand
l'interface est nue et n'apparaît que dans un seul paramètre (`!declared && !shared`). Le paramètre
scalaire est rattrapé par `try_interface_subtype_match`, pas le tableau.
