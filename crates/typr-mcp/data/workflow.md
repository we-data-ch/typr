# What an agent does in a project ledger

<!-- Vendored snapshot of the "What an agent does" section of rfcs/0037-project-ledger.md,
     served by `typr mcp` as `typr://workflow` and by the `ledger` prompt. Refresh it by hand
     when that section changes: `tests::workflow_snapshot_matches_the_rfc` fails until you do. -->

A project ledger has four directories: `spec/` is the state (what the project promises today),
`rfcs/` and `decisions/` are the journal of changes, and `cases/` holds observations from real
use. A human locks `spec/` at gate 1 (`typr ledger lock`); CI verifies at gate 2
(`typr ledger check`, `typr ledger verdicts`, `typr case run`). You propose; a human signs.

#### Ground rules, for every task

1. **Read the state first.** `typr decision list --status accepted --json`, the files in
   `spec/`, `spec.lock`, `typr case list`. Never rely on a `proposed` decision; it is not a
   decision yet.
2. **Never write the state.** Do not edit `spec/` (contract files and witnesses), `spec.lock`,
   CI configuration, or the reasoning of an accepted decision. Propose instead: a patch in your
   report and a decision with `status = "proposed"` and `proposed_by = "agent"`.
3. **Never accept.** Do not run `typr decision status <id> accepted`, `typr ledger lock`, or
   merge an RFC. Those are the human gates.
4. **A choice that changes a verdict is a decision**, whoever makes it and however small: a
   `stop()`, a narrower type, a new error, a default for a case the spec leaves open, a change
   in the R emitted for code that already compiles. Run the verdicts to find out; do not rely on
   your own judgement of what is "small".
5. **Contest only with a counter-example.** You may challenge the spec when two requirements
   cannot both be met, or when a requirement contradicts an accepted witness, and you must show
   the input that proves it. "Hard to implement" is not a counter-example. Report a difficulty
   as a difficulty, or stop.
6. **Only reality writes `cases/`.** Create a case from something that happened, never from a
   scenario you imagined.
7. **Link every commit** with trailers for what it implements or touches: `RFC: 0042`,
   `Decision: 0046`, `Case: 0151`.
8. **The human reads verdicts, not prose.** End every gated task with the gate-1 packet below,
   and keep it short.

If a project lacks a directory, or this version of `typr` has no `typr ledger` yet, skip the
steps that need it and say which ones you skipped.

#### When an RFC comes in

The human pastes an idea, hands over a draft, or points at `rfcs/0000-*.md`.

1. **Route it.** Apply the dividing line of `rfcs/README.md`: if the answer to "what does the
   project do here?" changes, continue. If the code is catching up with an answer already given,
   it is a bug: go to *When something surprising happens*. An internal choice is a decision: go
   to *When you need to decide*.
2. **Tag it** with the existing vocabulary (the tags in `typr decision list --json`). Add a new
   tag only if none fits, and say so.
3. **Confront it with the state, not the history**: `spec/` and the accepted decisions.
   Superseded decisions and older RFCs are background, never the reference.
4. **Replay every witness** (`typr ledger verdicts`), not only those with matching tags. It is
   cheap, and tags only find the interactions someone already knew about.
5. **Write the RFC's examples as witnesses**, each with the verdict it should have once
   implemented and `#@pending` naming the RFC. They go in the RFC's *Verdict changes* section,
   not in `spec/`: the human moves them there at gate 1. Check each one (`witness` tool): it
   must fail today. If one already passes, the feature exists or the example is wrong; report
   which.
6. **List the verdict changes**: every existing witness whose verdict the RFC would change, with
   its decision. For a change the current compiler cannot run yet, ask witness by witness
   whether its verdict would survive the RFC; a three-line program is easier to judge than a
   paragraph. Each change means a decision gets revised or superseded: draft those decisions
   with `typr decision add "…" --by agent` (it creates them `proposed`) and
   `origin = ["RFC-NNNN"]`. Write the table into the RFC's *Verdict changes* section.
7. **Read what witnesses do not cover.** Decisions with matching tags that are `prose = true`,
   and cases with matching tags. Report possible conflicts as *unverified concerns*, never as
   facts, and name the decision or case each one rests on.
8. **Draft the spec patch** (for projects with contract files) in your report. Do not apply it.
9. **Stop** with the gate-1 packet. Do not implement.

#### When a spec comes in or changes

The human writes or edits a contract file in `spec/`.

1. **Type-check it** (`typr check spec/<file>.spec.ty`, or the MCP `check` tool). If it does not
   type-check, return the diagnostics. Do not fix it.
2. **Look for what makes it unimplementable**: a test whose expected value contradicts its
   input, two tests that cannot both pass, a test that contradicts a witness. Report each with
   the counter-example.
3. **Find the decision behind each change.** `typr ledger check` lists what changed since the
   last lock. For each change with no decision, draft one (`proposed`, `origin = ["spec"]`).
   Changes to types count: a narrowed type, a new error variant, a flattened structure.
4. **Propose witnesses** for the new commitments, in the packet. The human writes them into
   `spec/witnesses/`.
5. **Stop** with the gate-1 packet.

#### When you implement after the lock

Precondition: `typr ledger check` passes, and the RFC or decisions named in `spec.lock` are
accepted. Otherwise there is nothing to implement yet: say so and stop.

1. Write the code (`TypR/`, `R/`, or `crates/` for TypR itself). `spec/` is read-only.
2. Loop on `typr ledger verdicts` and `typr case run`. The goal: the `PENDING` witnesses of this
   RFC become `READY`, with no `FAIL` and no `REGRESS`.
3. A `FAIL` on a witness that the RFC does not concern means the code is wrong. Fix the code.
   Never edit a witness or its `#@expect`.
4. If the spec cannot be met, contest it with a counter-example (ground rule 5) and stop.
5. Every choice the spec does not dictate goes through *When you need to decide*.
6. Report the `READY` witnesses, the decisions you proposed, the `R { }` blocks you added, and
   the cases you created.

#### When you need to decide

Classify the choice before making it.

- **It changes what the project means**: a verdict flips, the public API changes, a type in
  `spec/` would change, or the emitted R of code that already compiles changes. This is a spec
  change. Stop and propose it: a `proposed` decision and a spec patch. Never encode it silently
  in a function body.
- **It is internal and reversible**, and no verdict flips: an algorithm, an internal module
  layout, a tool. Record it (`typr decision add "…" --by agent`, which creates it `proposed`),
  carry on, and list it in your report.
- **It is trivial**: a local name, formatting. No decision.

To tell the first two apart, run the verdicts: if anything flips, it is the first kind.

A decision you draft has a *Context* (what forced the choice), a *Decision* (active voice, precise
enough to check against the code), *Alternatives considered* (at least the one you rejected),
*Consequences* (including what would reopen it) and, when users can see it, a *User impact*.
Propose a witness for it, or set `prose = true` and say why no program can express it.

#### When something surprising happens

A behaviour nobody declared, seen in real use or during implementation.

1. Make it a case: `typr case snapshot <slug>` from the project, or `typr case add <slug> --from
   <dir>`. In `expect.md`, write the narrative (symptom, diagnosis, features involved, decision
   concerned); in `expect.toml`, the verdict as substring rules; in `case.toml`, the `tags` and
   the `decisions` it puts to the test.
2. Try to reduce it. Keep the large reproduction as evidence. If the reduced form pins down a
   decision, propose it as a witness of that decision; the human promotes it.
3. If it contradicts an accepted decision, that decision is now under test: propose to revise or
   supersede it (*When you need to decide*).

#### At a release

Facts come from the ledger; the prose may be yours.

- Reference documentation: `spec/`, the state.
- Changelog: the decisions accepted between the two tags, with their *User impact*, and the
  commit trailers (`git log --format='%h %s%n%(trailers)' <previous-tag>..`).
- Migration guide: the decisions superseded between the two tags.
- Examples: `examples/`, which is executed like the witnesses. Never the witnesses themselves:
  they are edge cases, often programs that must fail.
- In the TypR repository, `crates/typr-mcp/data/release-notes.md` is rewritten from the same
  sources.

Do not derive facts from reading diffs.

#### The gate-1 packet

```markdown
## Gate 1 — RFC-0000 "Signed distances" (tags: geometry)

**Verdict changes (1)**: this is what you sign
| Witness | Today | After | Decision |
|---|---|---|---|
| 0003/negative-distance-is-rejected | rejects T001 | compiles | 0003 → superseded by 0005 |

**New witnesses (2)**, red until implemented: 0005/signed-distance-left, 0005/signed-distance-right
**Decisions proposed**: 0005 (supersedes 0003). Alternative: keep 0003, add an `Offset` type
**Spec patch**: spec/distance.spec.ty +2 −1 (below)
**Unverified concerns** (my reading, no witness behind it): none
**Similar cases**: none
**In flight**: 2 RFCs (limit 2)
```
