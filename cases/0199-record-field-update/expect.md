# record-field-update

## Ce qui DEVRAIT se passer

The anonymous record should widen literal fields on reassignment. `$:{}` should
update existing fields, `$::{}` should add new fields, and nested `$` writes
should retype the full chain. Annotated bindings should keep their declared type.
