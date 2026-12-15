# tag-value-accessor-rejections

Target case for `rfcs/0000-tag-value-accessor.md` (draft RFC, kept local): what `$value` must
refuse. It stays `open` until the RFC is implemented.

## Ce qui DEVRAIT se passer

`typr check` rejects the four accesses in `repro/TypR/main.ty`, each with a dedicated message:

| Line | Expression | Code | Message |
|---|---|---|---|
| 3 | `o$value`, `o: .Some(int) \| .None` | T069 | not every variant of (.Some(int) \| .None) carries a value |
| 6 | `n$value`, `n: .None` | T069 | `.None` carries no value |
| 9 | `m$value`, `m: .Aa(int) \| char` | T069 | `char` is not a tag |
| 12 | `pierre$value <- "Paul"` | T070 | the value of a tag is read-only |

T069/T070 are provisional numbers (see the RFC): use the codes free at implementation time.

## Aujourd'hui

All four are rejected, but with the generic record message
`Cannot access field 'value': type … is not a record`, which says nothing about tags.
