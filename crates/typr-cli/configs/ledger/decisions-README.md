# Decision log

The architectural decisions behind TypR, and why they were made. This directory is **tracked in
git** (see decision 0045; decision 0001 kept it local and has been superseded). RFCs are indexed
by the same tool, so `typr decision list` shows both.

Decisions are written in standard English, one Markdown file each.

**Before an architectural change, search here first:**

```bash
typr decision list --status accepted        # what is in force
typr decision list --grep uvr               # by topic (title and text)
typr decision list --doc rfcs/0031          # which decisions rest on this document
typr decision list --json                   # the same, for tools
typr decision show 7                        # one decision, or RFC-0028 for an RFC
```

**Recording and revising:**

```bash
typr decision add "Title" --tag toolchain --doc crates/typr-cli/src/toolchain/uvr.rs  # then fill in the file
typr decision status 7 accepted --note "reviewed"
typr decision revise 7 --note "what changed and why" --doc rfcs/0031-external-type-definitions.md
typr decision supersede 7 "New title"       # reverses it: creates the new one, links both
typr decision check                         # format, dead documents, supersede links
```

| You want to | Use | The old text |
|---|---|---|
| Clarify or amend, and the decision still stands | `revise` | stays, with a dated note under `## Revisions` |
| Reverse or replace it | `supersede` | stays, marked `superseded` and pointing to its replacement |
| Retire it with no replacement | `status <id> deprecated` | stays |

Do not rewrite the reasoning of an accepted decision after the fact: the point of the log is what
was known at the time.

`status` is `proposed`, `accepted`, `rejected`, `deprecated` or `superseded`. A `proposed` entry is
not a decision yet, so do not rely on it without checking with the maintainer. `docs` paths are
relative to the repository root and must point inside it.

A change to what the language means still goes through an RFC (`rfcs/README.md`). Use this log for
the choices an RFC does not cover: internal architecture, tooling, release, testing.
