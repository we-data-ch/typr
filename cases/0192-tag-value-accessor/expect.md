# tag-value-accessor

Target case for `rfcs/0000-tag-value-accessor.md` (draft RFC, kept local). It is a feature
case, not a bug: it stays `open` until the RFC is implemented, then gets frozen.

## Ce qui DEVRAIT se passer

`repro/TypR/main.ty` type-checks and runs:

- `pierre$value` and `pierre.value` on `.Personne("Pierre")` have type `char` and print `Pierre`;
- `p$value$x` chains into a record payload (`1`);
- `t$value` on `.Celsius(num) | .Fahrenheit(num)` has type `num` (`21.5`);
- `u$value` on `.Id(int) | .Nom(char)` has type `int | char` (`cle-7`);
- the `match` on `.Some(int) | .None` keeps working (`3`), and execution reaches the end.

The emitted R stores the payload under `value` (`list('Personne', value = ...)`) and reads it
with `[["value"]]`, in the tag literal, the variant constructors, the `match` bindings and the
validators. No `body` remains.

## Aujourd'hui

Type checking fails: `Cannot access field 'value': type .Personne("Pierre") is not a record`.

## Où

- typing: `processes/type_checking/field_access.rs`, called from `dollar_access.rs` and
  `dot_pipe_access.rs`;
- representation: `processes/transpiling/mod.rs` (`to_r_tag`, `tag_variant_pipeline`,
  `tag_body_validation`, `pattern_to_condition`), and both `std.R`
  (`crates/typr-cli/configs/src/std.R`, `crates/typr-mcp/data/std.R`).
