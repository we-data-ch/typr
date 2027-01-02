# the suffixes `T?`, `T~` and `T~?` expand to null and na unions

`num?` must type-check exactly like `num | null`, `num~` like `num | na`, and
`num~?` like `num | na | null`, including inside arrays. The existing
`name?: T` optional-parameter syntax remains separate and continues to provide
a default argument.
