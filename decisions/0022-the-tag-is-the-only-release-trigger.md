+++
title = "The tag is the only release trigger"
status = "accepted"
date = "2026-11-05"
tags = ["release", "ci"]
docs = ["publish.nu", "RELEASING.md", ".github/workflows/release.yml"]
+++

## Context

A single, immutable artifact identity, and a structural safeguard against drift between channels.

## Decision

The `release.yml` workflow triggers on a `push` of a `vX.Y.Z` tag (or `gh workflow run release.yml -f tag=vX.Y.Z`). `nu publish.nu ship` prepares the release (bump, commit, PR to `main`, merge) and then **creates and pushes the tag**.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

`publish.nu` is not the trigger; it is the tool that produces the tag.
