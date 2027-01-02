# bare-identical-is-not-erased

## Ce qui DEVRAIT se passer

`identical(mk(1.0), .Circle(1.0))` compare deux valeurs égales du même type : il doit rendre `TRUE` (RFC-0033, règle 1, qui cite `identical`).

Aujourd'hui l'appel est émis sans `erase()`, et les classes des deux valeurs diffèrent. Le cas 0150 ne couvre que la forme déclarée `@extern base::identical`.
