# dot-does-not-read-a-field

`p.x` on a record field or a data frame column is an error (T083) that points at `$`. The call
`p.twice()` is unchanged, and so is `.value` on a tag (rfcs/0000-tag-value-accessor.md).
