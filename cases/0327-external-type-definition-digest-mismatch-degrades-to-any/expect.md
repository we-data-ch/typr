# cached Type Definition with a digest mismatch degrades to untyped names, never a hard error

Source: `rfcs/0031-external-type-definitions.md`, "Failure modes are never hard errors" and
`crates/typr-cli/src/type_registry.rs::resolve_one_locked_definition` — a cache whose content
no longer hashes to the digest in `typr.lock` is skipped with a warning; its names stay untyped
for that run; the build does not fail.

## Ce qui devrait se passer

The case ships 0066's cache but appends a comment to `ty/core.ty`, so the computed digest no
longer matches the `digest` in `repro/typr.lock`. The expected output is a warning that the
cached copy does not match `typr.lock` (suggesting `typr types update gizmo`) and a successful
type check of the rest of the program.

`main.ty` deliberately does not call `gizmo`'s symbols: when a definition fails the digest check
its names are unknown to this run, and using one would be a separate unknown-symbol type error,
not a definition-resolution failure. This case pins the fail-open resolution (warning, build
success) and the digest-mismatch message.

## Vérification

The cache is bundled in the case and pointed to through `$XDG_CACHE_HOME` by the sandbox. A
future change that turns a digest mismatch into a hard error (or that silently ignores it and
loads the stale copy) breaks this case.
