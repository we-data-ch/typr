- **Status:** accepted
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-03

# A stabilization stage for the project ledger

## Summary

A language feature accepted at gate 1 of RFC 0037 may ship in a release as **unstable**: usable
only when the project opts in, and free to change or disappear. A third gate, run by a human,
**stabilizes** it once real use has produced enough evidence. Until then the spec does not
commit the language to the feature.

## Motivation

RFC 0037 protects the spec during implementation: gate 1 locks it, gate 2 verifies it. But a
locked spec is a commitment. Once a feature is accepted and locked, backing out means
superseding decisions and breaking whoever started to use it. Some features cannot be judged on
paper: refinement propagation (cases 0073 to 0093) took twenty cases after release to reach a
shape nobody had specified. For those, the honest sequence is "ship it, watch the cases, then
commit".

Today there is no way to say "accepted, but not promised". An RFC is either a draft or
implemented.

## Guide-level explanation

An RFC may say, in a new header line, `Stability: unstable (<feature-name>)`. After gate 1 and
implementation, the feature is in the release but off by default:

```toml
# typr.toml
[unstable]
features = ["record-bound"]
```

Without the opt-in, using the feature is an error that names it and says how to enable it. With
it, the compiler warns once per build that an unstable feature is on.

Meanwhile the ledger collects evidence under the feature's tag: cases found in use
(`found_in`, `shipped_in`), witnesses, the escape rate for that tag. When the maintainer judges
it ready, they run gate 3:

```bash
typr ledger stabilize record-bound --by 0052
```

The command refuses unless the conditions below hold. It records the feature as stable in
`spec/stability.toml`, which is part of the locked `spec/`, and the opt-in becomes a no-op
(still accepted, with a note, for one release).

To teach it to an R user: this is `experimental` in a package's lifecycle badge, with the
badge enforced by the compiler.

## Reference-level explanation

### The cycle gains a step

```
  1 RFC → 2 Confrontation → 3 Gate 1 → 4 Implementation → 5 Gate 2
        → 6 Release as unstable → 7 Use → 8 Gate 3 (human) → stable release
```

A feature that never reaches gate 3 stays unstable; it may be withdrawn by superseding its
decisions, with no migration guide owed.

### Declaring and recording stability

- An RFC header line `Stability: unstable (<name>)` names the feature. The name is also the tag
  carried by the feature's decisions, witnesses and cases, which is how the evidence is found.
- `spec/stability.toml` lists the features and their state, `unstable` or `stable`. It is part
  of `spec/`, so changing it changes `spec.lock`: only a human at a gate can do it.
- `typr.toml [unstable] features = [...]` is the project's opt-in. An unknown name is an error.

### Enforcement

Each unstable feature has a check in the compiler, keyed by its name. A use without opt-in is
rejected with a new code in the `T` range (to be allocated; the message names the feature and the
`typr.toml` line to add). The check is a single lookup before the feature's own rules run, so a
feature that is off adds no cost to the rest.

### Gate 3 conditions

`typr ledger stabilize <feature> --by <id>…` refuses unless all hold:

1. every witness tagged with the feature is `PASS` (none `PENDING` or `READY`);
2. no case tagged with the feature is `OPEN`;
3. at least one release has shipped the feature, and at least `N` cases or witnesses exist for
   it (default `N = 5`, set in `typr.toml [ledger]`);
4. the escape rate for the feature's tag is measured (see `shipped_in`) and below a threshold
   (default 25%);
5. `<id>` names an accepted decision recording the stabilization.

These are mechanical. They cannot say the design is right; gate 3 is still a human reading the
cases, with the conditions as a floor.

### `typr ledger status`

Adds a line per unstable feature: its age in releases, its cases, its escape rate, and which
conditions it still fails.

### Emitted R

None. Stability affects what the compiler accepts, not what it emits.

## Verdict changes

This RFC changes no existing witness. New witnesses (to move to `spec/witnesses/` at gate 1):

```typr
#@witness RFC-0000
#@expect rejects T067
#@pending RFC-0000
# An unstable feature used without the opt-in in typr.toml.
```

(The code `T067` is a placeholder until the code is allocated.)

## Gradual typing

Unaffected. A project that never opts in sees only stable behaviour, annotated or not.

## Drawbacks

- Two modes of the language to test: with and without each flag. Cases for an unstable feature
  must replay with the flag on.
- A feature "unstable" for years is a promise nobody keeps. Without a deadline, the stage can
  hide a refusal to decide.
- Users who opt in then complain when the feature changes; the cost moves to the release notes.
- Gate 3 adds one more thing only the maintainer can do, widening the bottleneck RFC 0037
  already names.

## Rationale and alternatives

- **Feature branches only.** No compiler change, but users cannot try the feature, so no case
  is ever found in use. The evidence gate 3 needs would not exist.
- **Nightly releases, as Rust does.** Heavier: a second release channel, a second CI matrix. The
  per-project opt-in gives the same evidence with one channel.
- **No stage: accept means commit.** Simplest. Fine for small features, costly for the ones
  whose shape only use reveals. The stage can stay unused for most RFCs.

Doing nothing costs little today, because the ledger has no consumers yet. The cost grows with
the number of accepted features that were committed too early.

## Prior art

- Rust: `#![feature(...)]`, nightly-only, stabilization reports and FCP. TypR borrows the
  per-feature flag and the explicit stabilization step, without the separate channel.
- TypeScript: `experimental*` compiler options and `--strict` families.
- R: the `lifecycle` package (`experimental`, `stable`, `deprecated`), which is documentation
  only. Here the compiler enforces it.
- Python: `__future__` imports, a per-file opt-in that later becomes the default.

## Unresolved questions

To settle before merge:

1. **Granularity of the flag**: per project (`typr.toml`) as proposed, or per file.
2. **Do conditions 3 and 4 have a place in the compiler**, or only in `typr ledger`? As written
   they live in the CLI, so a feature can be stable in the CLI's eyes and enforced elsewhere.

To settle during implementation:

3. The default `N` and escape-rate threshold.
4. How long the opt-in stays a no-op after stabilization.
5. Whether `typr syntax` marks lexemes of unstable features in the manifest, so grammars can
   colour them differently.

## Future possibilities

- A `deprecated` state symmetrical to `unstable`, with a migration guide generated from the
  superseded decisions.
- Gate 3 packets that list the cases and the escape-rate history, as gate 1 lists verdict
  changes.

## Implementation checklist

- [ ] `Stability:` header line read by `typr rfc` (or the ledger), and `spec/stability.toml`
- [ ] `typr.toml [unstable]` and the enforcement code in `typr-core`
- [ ] `typr ledger stabilize` and the extra `status` lines
- [ ] `cases/NNNN-slug/` covering a feature used without opt-in
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
