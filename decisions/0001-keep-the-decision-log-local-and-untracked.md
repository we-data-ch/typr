+++
title = "Keep the decision log local and untracked"
status = "superseded"
date = "2026-11-04"
tags = ["process"]
docs = ["rfcs/README.md"]
superseded_by = "0045"
+++

## Context

Architectural decisions were being forgotten, by the maintainer and by the AI tools working on the repository. `rfcs/` is the public record of language decisions, and `ai_context/` holds private working notes outside git, so internal choices had no dedicated home.

## Decision

Decisions live in `decisions/` at the root of the `typr` repository, written in English, one Markdown file each, managed by `typr decision`. The directory is git-ignored. RFCs are indexed by the tool and never copied here.

## Alternatives considered

- **Tracked in the public repository.** Gives history and PR review, but publishes working notes and makes links to the private `ai_context/` dead for everyone else.
- **A separate private git repository.** Gives history while staying private, at the cost of one more repository to maintain.
- **A standalone Nushell script instead of a subcommand.** Faster to change, but outside `cargo test`.

## Consequences

- Decisions can cite `ai_context/` and speak freely.
- **No history and no backup come with this directory.** `git clean -fdX` deletes it, and a new clone does not have it. `git init` inside `decisions/` would add history without changing anything for `typr`.
- CI cannot run `typr decision check`, so it is a local habit.
- Reopen this if someone else needs to read the log.

## Revisions

- 2026-12-03: Superseded by 0045: Track the decision log in the public repository
