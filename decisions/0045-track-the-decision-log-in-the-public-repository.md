+++
title = "Track the decision log in the public repository"
status = "accepted"
date = "2026-12-03"
tags = ["process"]
docs = ["rfcs/README.md"]
supersedes = ["0001"]
+++

## Context

Decision 0001 kept the log local so it could cite private `ai_context/` notes and speak freely. The log is now useful to contributors and to CI: readers of the public repository cannot see it, a fresh clone lacks it, and `git clean -fdX` deletes it. The private `ai_context/` directory is no longer present, so the links to it were already dead. Decision 0001 itself said to reopen when someone else needs to read the log.

## Decision

Decisions live in `decisions/` at the root of the `typr` repository, written in standard English, one Markdown file each, managed by `typr decision`. The directory is tracked in git. `docs` paths are relative to the repository root and point inside it; private notes are not referenced. RFCs are indexed by the tool and never copied here.

## Alternatives considered

- **Keep it local (0001).** No history, no backup, invisible to contributors and CI. Rejected now that others need to read the log.
- **A separate private git repository.** Gives history while staying private, at the cost of one more repository to maintain and no review alongside the code.
- **Track only a curated subset.** Two logs with ambiguous authority, and drift between them.

## Consequences

- The log gains history, backup and PR review; a fresh clone carries it, and CI can run `typr decision check`.
- Everything written here is public: decisions cannot cite private `ai_context/` notes or speak freely about people, credentials or unreleased plans.
- `typr decision` resolves `decisions/` from the current working tree, so each `git worktree` has its own copy.
- Reopen this if the log needs to hold private material again.
