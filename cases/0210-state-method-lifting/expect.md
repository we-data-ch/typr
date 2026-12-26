# state-method-lifting

## What SHOULD happen

`embed State<Personne>::*;` lets `jean.annee_prochaine()` mutate `jean` in place
(rfcs/0000-state-method-lifting.md). The call is rewritten to `update` wherever it
sits: top level, function body, loop, closure, module.
