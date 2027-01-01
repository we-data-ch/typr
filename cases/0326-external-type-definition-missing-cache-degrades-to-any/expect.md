# missing cached Type Definition degrades to untyped names, never a hard error

Source: `rfcs/0031-external-type-definitions.md`, "Failure modes are never hard errors" and
`crates/typr-cli/src/type_registry.rs::resolve_one_locked_definition` — a locked package whose
cache entry is absent is skipped with a warning; its names stay untyped for that run; the build
does not fail.

## Ce qui devrait se passer

`gizmo` is pinned in `repro/typr.lock` but the case ships an empty `cache/`, so
`$XDG_CACHE_HOME/typr/types/gizmo/<digest>/` does not exist. The expected output is a warning
that the definition is not in the local cache (suggesting `typr types update gizmo`) and a
successful type check of the rest of the program.

`main.ty` deliberately does not call `gizmo`'s symbols: when a definition cannot be loaded, its
names are unknown to this run, and using one would be a separate unknown-symbol type error, not
a definition-resolution failure. This case pins the fail-open resolution (warning, build
success) and the missing-cache message.

## Vérification

The empty `cache/` is copied into the sandbox and used as `$XDG_CACHE_HOME`, so the result does
not depend on a developer's machine cache. A future change that turns a missing cache into a
hard error (or that silently drops the warning) breaks this case.
