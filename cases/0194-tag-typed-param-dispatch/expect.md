# tag-typed-param-dispatch

Found on 2026-12-15 while preparing `rfcs/0000-tag-value-accessor.md`: the "helper function"
workaround for reading a tag's payload type-checks but crashes.

## Ce qui DEVRAIT se passer

```typr
let nom_de <- fn(p: .Personne(char)): char { match p { .Personne(n) => n } };
print(nom_de(.Personne("Pierre")));
```

prints `Pierre`, then `reached end`.

## Ce qui se passe

`typr check` accepts the program, but `typr run` fails:

```
Erreur dans UseMethod("nom_de", x) :
  pas de méthode pour 'nom_de' applicable pour un objet de classe "c('Personne', 'Tag', 'list')"
```

The function becomes an S3 generic (`nom_de <- function(x, ...) UseMethod('nom_de', x)` in
`R/generic_functions.R`), and its only method is emitted as `` `nom_de.Tag0` `` with
`#' @method nom_de Tag0`. `Tag0` is the name of the structural alias auto-registered for the
parameter type `.Personne(char)` (`push_alias_increment`,
`components/context/vartype.rs:233`, prefix `TypeCategory::Tag` + counter). No value ever
carries that class: a tag literal is `class = c('Personne', 'Tag', 'list')` (`to_r_tag`,
`processes/transpiling/mod.rs`), or `c('V', 'Union', 'Tag', 'list')` for a variant of a
declared union.

## Où regarder

Where the dispatch class of the first parameter is chosen for an S3 method: for a
`Type::Tag(name, ..)` it should be `name` (or `Tag`), and for a union of tags the union's
name or `Tag`, not the generated alias. The same mismatch probably hits every structural type
that gets a generated `<Category>N` alias and whose values do not carry that class. Check the
neighbouring cases before generalizing the fix.

Related: `cases/0003-was-declared-as-a-public-function.case/` (fixed) was the same kind of
mismatch for records: the value's class vector lacked the alias its methods were registered
under. Its fix may show which side to change here: add the class to the value, or dispatch on a
class the value already has.
