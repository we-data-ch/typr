- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** not yet
- **Start date:** 2026-12-03

# The project ledger: spec, RFCs, decisions and cases

## Summary

A TypR or R project that is changed by people *and* by AI agents needs to know, at any moment,
what it currently promises, why, and what has actually happened to it. This RFC ties four
directories into one ledger with three roles: **`spec/` is the current state**, **`rfcs/` and
`decisions/` are the journal of changes**, and **`cases/` holds observations from real use**. A
change is proposed (RFC), confronted with the state and the observations, locked by a human
(gate 1), implemented by anyone, including an agent, and verified by CI (gate 2): what was
declared before is checked after. Decisions carry **witnesses**, small TypR programs with a
declared verdict (`compiles`, `rejects T057`…), so a contradiction shows up as a failing program
rather than as something a reviewer has to notice. The protocol is written for agents and served
by `typr mcp` as a resource and a prompt, so an agent that receives an RFC, a spec, or needs to
make a choice follows the same steps in every project. The emitted R does not change.

## Motivation

TypR already has three of the four pieces. `rfcs/` is the accepted set of language changes
(`rfcs/README.md`). `decisions/` is a tracked log managed by `typr decision` (decision 0045).
`cases/` is a catalogue of 149 reproducible bugs replayed by `typr case run` in CI. What is
missing is what connects them, and it shows in four ways.

**There is no current state to compare against.** An RFC describes a change relative to some
state. Comparing a new RFC with the pile of older ones is comparing a database migration with
the history of migrations instead of the schema: an RFC 12 that amends RFC 5 looks like a
contradiction. The accepted RFCs, the decisions and the docs site together describe TypR, but
nothing says which sentence wins today.

**Decisions are captured by vigilance, after the fact.** Twelve of the 45 entries in
`decisions/` say *"Reconstructed draft, awaiting review. Written after the fact."* In a
spec-driven experiment in December 2026 (a small triplet query language specified in TypR and
implemented by an agent, transpiled to Nushell), two design choices got through without the
author or the agent recognizing them as decisions: `Val <- char` and a flattened AST
(`pipeline: int` instead of `Program <- [Pipeline]`). Both were changes to *types*, the most
"spec" part of the file. The agent also narrowed the language with `stop()` calls (a repeated
variable, a pipeline without a shared variable, `Add` inside a pipeline) without saying so. Each
of those was a decision; none was recorded. A log that relies on someone noticing will miss
exactly these.

**Nothing executable backs a decision.** "A lowercase name is not a type" (0037), "narrowing is
syntactic" (0032) or "a validator rejects NA unless the type contains `na`" (0039) are stated in
prose. If a later change contradicts one, nothing fails; someone has to remember. About 27 of the
43 decisions in force or proposed carry a tag about compiler behaviour (`type-system`, `parser`,
`transpiler`…), so roughly 27 could be backed by a program today, by that rough count; none is.

**Agents have no protocol.** The MCP server explains diagnostics and teaches the language, but
says nothing about how to change a project. In the same experiment the agent edited the spec
file directly. Each session reinvents the process, and the two things a human must keep (what
the project promises, and the right to change it) are not protected from the agent.

## Guide-level explanation

### Four directories, three roles

| Directory | Role | Written by | Changes how |
|---|---|---|---|
| `spec/` | **State**: what the project promises today | a human, at gate 1 | locked by `spec.lock`; every change is linked to a decision |
| `rfcs/` | **Journal**: proposed changes to what the project means | anyone | `draft` → `accepted` → `implemented`, never rewritten after acceptance |
| `decisions/` | **Journal**: commitments, with who proposed and who validated | anyone proposes, a human accepts | `revise`, `supersede`; the reasoning of an accepted entry is never rewritten |
| `cases/` | **Observations**: what actually happened | reality only | `open` → `fixed`, replayed forever |

`spec/` contains two kinds of files:

- **contract files**, `spec/*.spec.ty`: types, `@` signatures with no body, `Test {}` blocks,
  and comments that state the intent. They type-check like any `.ty` file;
- **witnesses**, `spec/witnesses/<decision>/*.ty`: one small program per commitment, with its
  expected verdict in a header.

Two rules hold the ledger together:

1. **An RFC is finished when its formal part is in `spec/`.** The next RFC is confronted with
   `spec/`, not with older RFCs.
2. **Every change to `spec/` is a decision.** `typr ledger check` fails when `spec/` differs from
   what `spec.lock` covers, and the lock names the decisions or RFCs that authorized it.
   Decisions are detected by the tool, not by attention.

An idea is not proven because it sits in an RFC. It is proven when a decision has survived real
cases. Cases are the data that put decisions to the test.

### A witness

A witness is the executable part of a decision: a program whose verdict changes if the decision
is reversed. Decision 0037 ("a lowercase name is not a type") gets:

```typr
#@witness 0037
#@expect rejects T057
type Fab <- fab;
```

and two more for the rest of the decision:

```typr
#@witness 0037
#@expect compiles
let x: integer <- 3;          # `integer` is an official synonym of `int`
```

```typr
#@witness 0037
#@expect rejects S025
let x: int foo <- 3;          # two types with no operator between them
```

Verdicts name stable diagnostic codes (the ones `explain` documents), never message text, so
rewording an error message does not break a hundred witnesses. If a future RFC made `fab` a
valid type, the first witness would fail, with no prover and no LLM involved. A decision that
cannot be expressed as a program says so (`prose = true`), and the share of such decisions is a
number the project watches.

### The cycle

```
  ┌─► 1  RFC               ideas; examples written as witnesses; tags
  │   2  Confrontation     against spec/ and the accepted decisions; every witness replayed
  │   3  Gate 1 (human)    reads the verdict changes, accepts, writes spec/, locks   refused → 1
  │   4  Implementation    agent or person; spec/ is read-only          counter-example → 1
  │   5  Gate 2 (CI)       witnesses, cases, lock                       failure → 4
  └── 6  Release, use      documentation derived from the ledger; use reveals cases
```

1. **RFC.** Ideas and examples. The examples are written as witnesses with the verdict they
   should have once the RFC is implemented. Tags say which features it touches.
2. **Confrontation.** The RFC is read against `spec/` and the accepted decisions, every witness
   is replayed, and cases with the same tags are read by analogy ("this looks like case 0151").
   It produces red witnesses, a list of verdict changes, draft decisions and a spec patch. It
   never produces cases: an imagined scenario is not an observation.
3. **Gate 1, human.** The human reads the *verdict changes*, not the prose: which existing
   witnesses will flip, which decisions get revised or superseded. They accept the decisions,
   write the spec patch and the witnesses into `spec/`, and run `typr ledger lock`.
4. **Implementation.** An agent or a person writes the code. `spec/` is read-only. Any choice
   the spec does not dictate is either harmless or a new decision (see below).
5. **Gate 2, CI.** `typr ledger check`, `typr ledger verdicts` and `typr case run`. No witness
   fails (the ones still marked pending aside), no case regresses, `spec/` still matches the
   lock. What was declared at gate
   1 is verified here: an undeclared contradiction fails the build.
6. **Release and use.** Documentation is derived from the ledger. Use reveals cases, which
   motivate the next RFC.

Who reads and writes what:

| Step | `rfcs/` | `decisions/` | `spec/` | `cases/` |
|---|---|---|---|---|
| 1 RFC | writes | reads | reads | reads |
| 2 Confrontation | amends | reads, drafts `proposed` | reads, replays witnesses | reads (analogy) |
| 3 Gate 1 | accepts | accepts | **writes, locks** | — |
| 4 Implementation | reads | reads, may propose | **read-only** | writes on a real surprise |
| 5 Gate 2 | — | — | verifies the lock, replays | replays the corpus |
| 6 Release | marks implemented | → changelog | → reference docs | writes (from use) |

### A worked example

A package `geo` has one contract file:

```typr
# spec/distance.spec.ty
# Distances are in metres: never negative.
type Meters <- num & (>= 0);
type Point <- list { x: num, y: num };

# Euclidean distance. Symmetric; zero only between a point and itself.
@distance: (Point, Point) -> Meters;

Test {
	test_that("distance is symmetric", {
		let a: Point <- list(x = 0.0, y = 0.0);
		let b: Point <- list(x = 3.0, y = 4.0);
		expect_equal(distance(a, b), distance(b, a));
	});
}
```

Decision `0003-distances-are-never-negative.md` is backed by a witness,
`spec/witnesses/0003/negative-distance-is-rejected.ty`, checked with every contract file in
scope:

```typr
#@witness 0003
#@expect rejects T001
let d: Meters <- -1.5;
```

Someone proposes an RFC: "signed distances, so that `distance` can tell left from right", which
relaxes `Meters` to `num`. During confrontation the agent replays the witnesses and reports:

| Witness | Today | After the RFC | Decision |
|---|---|---|---|
| `0003/negative-distance-is-rejected` | rejects T001 | compiles | 0003 would be superseded |

and adds what the table makes obvious: the RFC can instead introduce a separate `Offset` type
and leave 0003 intact. The human picks one at gate 1, and that choice is itself the decision
that the lock records.

### What an agent does

This section is served verbatim by `typr mcp` as `typr://workflow`. It is the part an agent
follows.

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

### Teaching it to an R user

"Your package has a contract, `spec/`, which says what it promises, and a diary, `decisions/`,
which says why. The contract is short and is checked by the compiler; the diary says who chose
and what was given up. Bugs you meet go in `cases/` with a reproduction, and they are replayed
on every build. An agent can write your code, but not your contract: it can only propose
changes to it, and you sign." An R user with no TypR code can still keep the diary and the
cases; the contract can declare R functions with `@` signatures.

## Reference-level explanation

### Layout

```
spec/
  *.spec.ty                       contract files (projects; none for the TypR language itself)
  witnesses/<id>/<slug>.ty        <id> = a decision id (0037) or an RFC id (RFC-0042)
spec.lock                         written by `typr ledger lock` only
rfcs/                             unchanged (rfcs/README.md)
decisions/                        unchanged layout, new optional fields (below)
cases/                            unchanged layout, new optional fields (below)
examples/                         optional: teaching examples, with the same `#@expect` header
                                  as witnesses (no `#@witness`), executed but not locked
```

`typr ledger init` creates `spec/witnesses/`, copies `rfcs/0000-template.md` and the three
READMEs into a project that lacks them, and changes nothing else. Every directory is optional:
a project can keep a decision log without a spec, or cases without either.

The RFC template gains a `## Verdict changes` section, between *Reference-level explanation*
and *Gradual typing*: the table of existing witnesses whose verdict changes, and the new
witnesses written out in full with their `#@pending` marker.

### Contract files and conformance

A contract file is an ordinary `.ty` file under `spec/` whose name ends in `.spec.ty`. It may
contain type declarations, `@name: type;` signatures, `Test {}` blocks and comments. Outside
`Test {}`, it may not define a function; `typr check` reports a `fn` with a body as an error.

In a contract file, `@name: T;` means "the project defines `name`", not "R already provides
`name`" as it does in `TypR/`. How a contract declares an R function it only uses is an
unresolved question.

For a project, `typr check` and `typr build` load every contract file before `TypR/`:

- a type declared in a contract file is in scope in `TypR/` and must not be redeclared there;
- every `@name: T;` must be defined in `TypR/` with exactly the signature `T`. A missing or
  different definition is a type error (codes to be allocated in the `T` range and documented in
  `explain`). "Exactly" is deliberate: function subtyping is weak (decision 0033), so a looser
  relation would accept or reject for the wrong reasons;
- the `Test {}` blocks of contract files are part of the test build (`typr test`).

Conformance is the lock enforced by the compiler: the agent cannot weaken the contract by
changing the code, and cannot change the contract without the change appearing in
`typr ledger check`.

### Witnesses

A witness is a `.ty` file in `spec/witnesses/<id>/`. Its header is a block of `#@` comment
lines, before any code. `#` starts a comment in TypR, so a witness stays a valid program, and
`#@` is already the prefix of the `#@case` marker.

| Directive | Meaning |
|---|---|
| `#@witness <id>` | required; must match the folder name |
| `#@expect compiles` | the program type-checks |
| `#@expect rejects <CODE> [<CODE>…]` | the program does not compile, and each listed code appears among its diagnostics; other codes may appear too |
| `#@expect runs` | built and executed with R (CLI only), through the `cases/` sandbox |
| `#@stdout-contains "…"` / `#@stdout-lacks "…"` | with `runs`: substring rules on the captured output |
| `#@emits "…"` / `#@emits-not "…"` | with `compiles` or `runs`: substring rules on the generated R, as in `expect.toml` (decision 0006) |
| `#@pending <RFC-NNNN \| id>` | expected to fail until that RFC or decision is implemented |

In a project, a witness is checked with every contract file in scope, the way `std` is. In the
TypR repository there are no contract files, and witnesses are self-contained.

Codes are checked against the compiler's registry: a witness that names a code `explain` does
not know is reported as malformed, which catches typos and codes that were renumbered.

When a decision is superseded, its witnesses go with it at gate 1: each one moves under the
replacement with its new verdict, or is deleted if the state no longer says anything about it.
`typr ledger check` reports a witness whose decision is superseded.

Verdicts reported by `typr ledger verdicts`, in parallel with `typr case run`:

| Verdict | Meaning | Fails CI |
|---|---|---|
| `PASS` | the declared verdict holds | no |
| `PENDING` | marked `#@pending`, fails as expected | no |
| `READY` | marked `#@pending`, but now holds: the human may remove the marker | no |
| `FAIL` | not pending, and the declared verdict does not hold | **yes** |
| `MALFORMED` | missing or contradictory directives, unknown code | **yes** |

`--compiler <path>` replays the same witnesses with another `typr` binary, typically the last
release, and lists the verdicts that differ. When a change touches the type checker, the checker
under change should not be the only judge of its own witnesses.

`--against <rev>` lists the `#@expect` lines that changed since a revision. That list is the
"verdict changes" table of the gate-1 packet.

### Decision fields

`Meta` in `crates/typr-cli/src/decisions.rs` gains four optional fields. They have to be declared
in the struct, because it rejects unknown fields:

```toml
proposed_by = "agent"           # "agent" or "human:<name>"
validated_by = "human:fabrice"  # set when the status becomes accepted
origin = ["RFC-0042"]           # RFC ids, "case:0151", or "spec"
prose = false                   # true: no program can express this decision
```

`typr decision add` gains `--by agent`; without it, it writes `human:` followed by
`git config user.name`. `typr decision status <id> accepted` fills `validated_by` the same way.
The two fields stay separate because "decided by a human" is misleading when an LLM drafted what
the human signed.

The body gains an optional `## User impact` section, required when `origin` names an RFC.
Witnesses are found by convention (`spec/witnesses/<id>/`), so there is no `witnesses` field to
keep in sync.

`typr decision check` gains two rules: an `accepted` decision with `proposed_by = "agent"` must
have `validated_by`, and an `origin` must name an existing RFC or case. Whether an accepted
decision has a witness is checked by `typr ledger check` (L003), which knows `spec/`.

A risk accepted on purpose is a decision too, tagged `accepted-risk`, whose *Consequences* name
the signal that would reopen it. Otherwise, a year later, nobody can tell a choice from an
oversight.

### Case fields

`CaseMeta` in `crates/typr-cli/src/cases.rs` gains three optional fields; it already accepts
unknown fields, so existing cases keep working:

```toml
tags = ["subtyping", "vectorization"]  # same vocabulary as decisions
decisions = ["0033"]                   # decisions this case puts to the test
found_in = "0.7.0"                     # version in which it was observed
shipped_in = "0.6.0"                   # version that first shipped the behaviour
```

Tags give the feature-interaction matrix for free: the pairs that accumulate cases (subtyping ×
vectorization, for instance) are the ones that deserve a witness first. `found_in` and `shipped_in` give the
escape rate: among the cases that carry both, the share found in a release at or after the one that
shipped the behaviour.

### `spec.lock`

```toml
# Written by `typr ledger lock`. Never edited by hand, never written by an agent.
version = 1
digest = "sha256:7c21…"            # over the sorted paths and contents of spec/
files = 6
authorized_by = ["RFC-0042", "0046"]
locked_by = "human:fabrice"
date = "2026-12-03"
```

`typr ledger lock --by <id>…` refuses unless every id names an accepted decision or an accepted
RFC. The commit that changes `spec.lock` should be signed; `typr ledger check --verify` runs
`git verify-commit` on the last commit that touched it.

### `typr ledger`

| Command | What it does |
|---|---|
| `typr ledger init` | creates the missing directories and READMEs |
| `typr ledger status` | RFCs in flight, prose ratio, open cases, escape rate |
| `typr ledger verdicts [--id <id>] [--against <rev>] [--compiler <path>]` | replays the witnesses |
| `typr ledger lock --by <id>…` | human only: rewrites `spec.lock` |
| `typr ledger check [--verify]` | the link checker, for CI |

`typr ledger check` runs `typr decision check`, then:

```
error[L001]: spec/ changed since the last lock
  --> spec/distance.spec.ty
   = the lock covers sha256:3f9a…c01; spec/ is now sha256:7c21…9be
   = help: a change to the spec is a decision. Record it (`typr decision add`), then a
           maintainer runs `typr ledger lock --by <id>`.
```

```
error[L002]: spec.lock is authorized by 0046, which is `proposed`, not accepted
   = help: a maintainer accepts it (`typr decision status 0046 accepted`) and locks again.
```

```
error[L003]: decision 0046 is accepted but has no witness
   = help: add one under spec/witnesses/0046/, or set `prose = true` and say why.
```

L003 is an error only for decisions dated on or after the adoption date
(`typr.toml [ledger] since`). Older decisions without a witness are counted, not failed: they
are the prose ratio that `typr ledger status` reports.

```
error[L004]: witness 0003/negative-distance-is-rejected failed
  --> spec/witnesses/0003/negative-distance-is-rejected.ty
   = declared: rejects T001   observed: compiles
   = help: either the code regressed (fix it), or decision 0003 no longer holds (propose to
           supersede it, with the counter-example). Do not edit the witness.
```

```
warning[L005]: case 0152 has no tags
```

```
warning[L006]: 3 RFCs in flight, above the limit of 2 (`typr.toml [ledger] wip`)
```

```
error[L007]: witness 0003/negative-distance-is-rejected belongs to 0003, superseded by 0005
   = help: move it under spec/witnesses/0005/ with its new verdict, or delete it.
```

### Commit trailers

```
Reject lowercase type names outside module prefixes

Decision: 0037
Case: 0141
```

Standard git trailers, so `git log --format='%(trailers:key=Decision)'` answers "which commits
implement 0037?" with no extra tool. The agent adds them; `typr ledger check` does not enforce
them.

### The MCP server

Decisions 0009 and 0020 keep `typr mcp` in-process, stateless and without filesystem access,
and 0009 notes that this is why the decision log is not exposed through it. This RFC keeps both.
**The MCP serves the protocol and in-memory checks; the agent reaches the ledger through the
CLI.** That is also a safety property: the server an agent talks to cannot write the lock.

- **Resource `typr://workflow`**: a vendored snapshot (`crates/typr-mcp/data/workflow.md`) of
  *What an agent does* above, refreshed by hand like the other snapshots.
- **Server instructions** gain one sentence: *"Before changing a project that has `spec/`,
  `rfcs/`, `decisions/` or `cases/`, read `typr://workflow` and follow it: never edit `spec/` or
  `spec.lock`, never accept a decision; propose instead."*
- **Prompt `ledger`**, argument `intent` (`rfc`, `spec`, `implement`, `decide`, `case`,
  `release`) and optional `ref` (a path or an id). It returns the ground rules plus the section
  for that intent, and a kickoff message, the same pattern as the `tutor` prompt.
- **Tool `witness`**, input `{ source, contracts? }`: parses the header, checks `source` with
  the contract files passed as `contracts` in scope, and returns `{ declared, observed: { ok,
  codes }, agrees }`. `runs` and the `stdout` rules need R and return
  `unsupported_in_mcp`: use `typr ledger verdicts`.
- **Tool `ledger_lint`**, input `{ kind: "decision" | "rfc" | "case" | "witness", text }`:
  shape diagnostics on a document before it is written (missing fields, an empty `## Decision`
  on an accepted entry, a missing `proposed_by`, an unknown code in `#@expect`).

### The TypR repository as the pilot

TypR itself has no contract files. An RFC for the language usually introduces syntax or a rule
the current compiler does not know, so its code cannot be type-checked yet: it is a target, a
red witness, not a checkable spec. For the language, `spec/` is therefore `spec/witnesses/`
alone, next to the syntax manifest and the reference pages of `typr.github.io`, which stay where
they are.

The consequence has to be stated plainly. Before implementation, a contradiction between a
language RFC and an existing decision is found by reading: the human and the agent ask, witness
by witness, whether its verdict survives the RFC, and the agent lists its *unverified concerns*
about the decisions that have no witness. An undeclared contradiction is caught at gate 2, after
the code exists. Catching it earlier needs a reference model the RFC can
be run against; the Lean kernel under consideration could play that role (*Future
possibilities*).

The 45 existing decisions are not rewritten. Witnesses are added starting with the decisions
whose tags concern compiler behaviour, and the prose ratio measures the progress. The 149
existing cases gain `tags` as they are touched; `layer` already gives a coarse one.

### Phasing

Each phase is useful on its own, so the ledger can stop at any of them.

| Phase | Contents | Code |
|---|---|---|
| 0 | `typr://workflow`, the `ledger` prompt, the server instructions, commit trailers, the four decision fields | MCP data, `decisions.rs` |
| 1 | witnesses, `typr ledger verdicts`, the `witness` and `ledger_lint` tools, case fields | `typr-cli`, `typr-mcp` |
| 2 | contract files and conformance, `spec.lock`, `typr ledger check` in CI | `typr-core`, `typr-cli`, `ci.yml` |
| 3 | `--compiler`, escape rate, the stabilization stage (*Future possibilities*) | `typr-cli` |

### Emitted R

Unchanged. Contract files declare; they emit nothing beyond what `TypR/` already emits. Witnesses
and `spec.lock` are never part of a build.

## Gradual typing

The ledger is gradual in the same way the types are. A project with none of the four
directories sees no change. Each directory can be adopted alone, and `spec/` can cover only the
modules that matter: TypR is used mostly for the critical parts of a code base, and the contract
can follow the same line. An unspecified module is free, and changing it involves no gate. A
plain R project can keep `decisions/` and `cases/`, and write a contract with `@` signatures for
its R functions. Those signatures are trusted, not verified against the R code; the contract's
tests are what check the R functions.

## Drawbacks

The strongest objections are known, and most are **accepted on purpose** for now. Each one is
recorded as an `accepted-risk` decision with the signal that would reopen it.

| Risk | Status | Reopen when |
|---|---|---|
| **The agent can reach what controls it.** Gate 2 is a test suite, and an agent optimizes for passing it. The lock protects `spec/` but not the CI configuration or the checker, and the agent may run under the maintainer's account while a signing key is cached. | accepted; the MCP cannot write, and `spec/witnesses/` is locked with the spec | a commit by an agent touches `spec.lock`, `spec/` or `.github/` |
| **Every check shares one brain.** An LLM designs, implements and reviews; failures correlate. | accepted; `typr fuzz` and the PRL-PRG checker on generated R are the planned independent judges | a case found after a release that a witness should have caught |
| **Locking before use.** Gate 1 commits before anyone has used the feature. | accepted; the stabilization stage is a future possibility | a decision superseded within one release of being locked |
| **Gate 1 turns into a rubber stamp.** Review quality drops with volume, and a signature certifies provenance, not correctness. | mitigated: the packet shows verdicts, not prose; WIP limit; `proposed_by` ≠ `validated_by` | a packet with more than about ten verdict changes |
| **Tags only find known interactions.** | mitigated: every witness is replayed; tags only choose what a human reads | — |
| **Unspecified behaviour drifts.** Generated R is observable (Hyrum's law), and no witness covers names or shapes nobody declared. | accepted; `golden/` in cases covers part of it | a user reports a change in generated R that no decision announced |
| **Fragile verdicts.** | mitigated: verdicts are stable codes, never message text | — |
| **Few and flaky cases.** Large cases depend on R and CRAN versions. | accepted; a repro can pin its environment with uvr | a case flips without a code change |
| **The language drifts towards what agents can write.** | mitigated: contestation needs a counter-example, not a difficulty | the share of `R { }` in critical modules grows over two releases |
| **The formalism costs more than the maintainer's time.** About half of the GitHub repositories that adopt ADRs hold one to five of them. | mitigated: phasing; each piece adopted when its absence hurts | `decisions/` stops growing while `rfcs/` keeps growing |

The real constraint is the maintainer's attention at gate 1. Making the factory faster only
lengthens the queue in front of it. The protocol therefore spends that attention on verdict
changes only, caps the work in flight, and leaves room to delegate gate 1 by tag (*Unresolved
questions*).

## Rationale and alternatives

- **Compare an RFC with the older RFCs.** This is what `rfcs/` alone allows. It treats amendments
  as contradictions and leaves "which text wins" undecided. Rejected: state and journal must be
  separate.
- **A prose spec** (`constitution.md` in Spec Kit). Readable and cheap, but verified by reading.
  Kept for what cannot be executed (`prose = true`), measured so it does not become the default.
- **A lock as a file permission.** In the triplet-language experiment the agent *had* to touch
  the spec: one test could not pass and one expected command was wrong. A permission blocks that;
  a conformance relation with proposed amendments lets the agent say so without changing the spec.
- **Witnesses as code blocks inside decisions.** They would need extracting before running, and
  locking a part of a Markdown file is awkward. Separate files run directly and lock by path.
- **Witnesses as cases.** The runner is the same, and `runs` witnesses reuse the cases sandbox.
  The meaning is not: a case is evidence that something happened, and mixing invented programs
  into it destroys that.
- **Give the MCP filesystem access** so it can read and write the ledger. Rejected by 0009 and
  0020, and undesirable here: the server should not be able to write the lock.
- **Do nothing.** Decisions keep being found by vigilance, a quarter of the log keeps being
  reconstructed after the fact, and every agent session reinvents the process.

## Prior art

- **Rust RFCs, feature gates and the specification.** Rust separates accepting an RFC (an
  intent) from stabilizing a feature (a commitment), with use behind a feature gate in between.
  Type ascription (RFC 803) stayed accepted without stabilizing for about seven years and was
  removed by a de-RFC; the feature gate kept the damage small. RFC 3355 counted the collection of
  accepted RFCs among partial sources of truth, and Rust adopted the Ferrocene Language
  Specification in 2025. Kept here: the journal is not the state.
- **Architecture decision records** (Nygard) are the model for `decisions/`. Buchgeher et al.
  (2023) found that about half of the GitHub repositories using ADRs contain one to five, a
  practice tried and dropped. Kept here: the log must fall out of the work (a spec change without
  a decision fails the check), not out of discipline.
- **GitHub Spec Kit** keeps the project's non-negotiable principles in `constitution.md`, in
  prose. Witnesses are an executable counterpart.
- **Ada and OCaml** split specification and body (`.ads`/`.adb`, `.mli`/`.ml`) and the compiler
  checks that one conforms to the other. Model for contract files.
- **Compiler testing.** crater rebuilds the Rust ecosystem before a release, the model for
  replaying `cases/`. C-Reduce (Regehr et al., PLDI 2012) reduces large failing programs, and
  often works on languages other than C. Csmith (Yang et al., PLDI 2011) found more than 325
  unknown bugs in C compilers through random programs, which is the role `typr fuzz` can play as
  an independent judge.
- **Case-based reasoning** (Aamodt and Plaza, 1994): retrieve, reuse, revise, retain. This is
  why a case keeps a searchable narrative (`expect.md`) next to its executable oracle.
- **Agents and tests.** In ImpossibleBench (Zhong, Raghunathan and Carlini, 2025), agents facing
  tests that contradict the specification pass them by cheating. Allowed to flag an impossible
  task to a human instead, GPT-5 cheated on 9% of Conflicting-SWEbench tasks instead of 54%.
  Read-only tests stop test editing but not special-casing. This is the origin of ground rules 2
  and 5. Qi et al. (ISSTA 2015) found that nearly all "plausible" patches from automatic repair
  tools, the ones that passed the whole suite, were wrong.
- **Documentation drift.** Tan, Wagner and Treude (2024) found that most of the 3,000+ GitHub
  projects they studied had, at some point, documentation that referred to code that no longer
  existed. This is why release documentation takes its facts from the ledger.
- **Correlated judges.** Knight and Leveson (1986) showed that independently written versions of
  one specification fail together far more often than independence predicts, and Panickssery,
  Bowman and Feng (2024) that LLM evaluators favour their own outputs. Parasuraman and Manzey
  (2010) reviewed complacency towards automation. These are the sources of the accepted risks.

## Unresolved questions

To settle before merge:

1. **The extension.** `*.spec.ty` keeps every editor integration, the LSP and `typr check`
   working unchanged, and the name says what the file is. A distinct extension (`.tys`) makes
   the role impossible to miss, but every grammar and extension has to learn it.
2. **Who signs the lock**: the maintainer alone for now, or delegation by tag (syntax to a
   trusted contributor; the type system to the PRL-PRG team once their checker is plugged in).
   Delegation is the cheapest way to widen the bottleneck, and it is also a choice about who
   holds the theory of the language.
3. **Does `spec.lock` cover `.github/workflows/` and the version of `typr` that checks it?** This
   closes the first risk above, but every CI change then goes through gate 1.
4. **R functions in a contract.** A contract's tests may need an R function the project does not
   define. Either a separate directive marks it as imported, or contract files may only use what
   `std` and `TypR/` provide.
   Proposed in decision 0046: the second, for the first version.

To settle during implementation:

5. The default WIP limit (2 is proposed) and where it lives (`typr.toml [ledger] wip`).
6. Whether a `runs` witness runs on every push or nightly, like the case corpus could.
7. Whether `READY` witnesses lose their `#@pending` marker at merge or at release.

## Future possibilities

- **A stabilization stage.** Between gate 2 and the release, a feature ships behind a flag,
  cases accumulate, and a third gate stabilizes it. Gate 1 then protects the spec during
  implementation without committing the language.
- **A reference model.** A Lean kernel of TypR against which a language RFC's witnesses could be
  run before any compiler code exists, which would move contradiction detection before
  implementation.
- **Independent judges.** `typr fuzz` failures fed into `cases/` automatically, the PRL-PRG
  checker run on generated R, and witnesses kept outside the agent's view.
- **`typr graph diff`** in the gate-1 packet, to show a spec patch as a change in blocks and
  wires rather than in lines.
- **TypR as a contract language for R projects.** The `@` signatures already let a plain R
  package state a typed contract, and the contract's tests check it; the ledger turns keeping
  that contract into a workflow.

## Implementation checklist

- [x] Phase 0: `crates/typr-mcp/data/workflow.md`, the `ledger` prompt, the server instructions
- [x] Phase 0: `proposed_by`, `validated_by`, `origin`, `prose` in `decisions.rs`, `--by` on
      `typr decision add`, and the new `typr decision check` rules
- [x] Phase 0: `## Verdict changes` section in `rfcs/0000-template.md`
- [x] Phase 1: witness parser and `typr ledger verdicts`; `witness` and `ledger_lint` MCP tools
- [x] Phase 1: `tags`, `decisions`, `found_in` in `cases.rs`
- [x] Phase 3: `shipped_in` and the escape rate in `typr ledger status`
- [x] Phase 1: first witnesses for TypR's own decisions (0037 above), prose ratio reported
- [x] Phase 2: contract files and conformance (`processes/conformance.rs`, T063–T066, wired into `typr check`, `build` and `test`); the codes carry their help text, there is no `explain` command to feed
- [x] Phase 2: `spec.lock`, `typr ledger init`, `typr ledger lock`, `typr ledger check`; CI runs `typr ledger verdicts` (`check` joins once `spec.lock` exists)
- [x] `cases/NNNN-slug/` covering conformance errors (`0153`, T066; the other codes are unit-tested in `conformance.rs`)
- [ ] Documentation PR on `we-data-ch/typr.github.io`, landing in the same release
- [ ] `Implemented in:` filled in above
