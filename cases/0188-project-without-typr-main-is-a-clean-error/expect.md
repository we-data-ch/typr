# a project without TypR/main.ty is a clean error, not a panic

The project has a `spec/` and no `TypR/main.ty`: its author had put the program in `spec/`.
`typr check` panicked with `Path "TypR/main.ty" not found`.

Expected: exit code 1 and a message saying that `TypR/main.ty` is the entry point of a project
and that `spec/` holds contract files, checked against `TypR/` but never compiled.

Where: `engine::read_source`, used by `parse_code` and `parse_code_with_info`.
