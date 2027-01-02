# external Type Definition above its `until` ceiling degrades to Any

Source: `rfcs/0031-external-type-definitions.md`, "Version compatibility: a floor, not a range" and
"`typR/registry.md` §13 J2" — an installed version above a declared `until` is **not** a hard error:
TypR warns and degrades the definition's entries to `Any`.

## Ce qui devrait se passer

`gizmo` is locked with `r_version_seen = "3.0.0"`, while its manifest declares
`until = "2.0.0"`. The project has no `typr.toml`, so the default `trust = "T2"` also applies,
but the version ceiling alone is enough: every entry of the definition must degrade to the
variadic `Any` function, never a hard type error.

`main.ty` calls `spin_gizmo("not-an-int")` — the wrong argument *type* for the declared
`(int) -> int` signature, but the call must still type-check because the degraded function is
variadic and returns `Any`.

## Vérification

The case bundles the matching cache under `cache/typr/types/gizmo/<digest>/` (the digest is
recomputed after adding `until` to the manifest) and points `$XDG_CACHE_HOME` at it through the
case sandbox. The lock's `r_version_seen` is the observed R package version, which is what the
`since`/`until` comparison uses.

A future change that starts enforcing `until`, or that turns the out-of-range version into a
hard error, breaks this case.
