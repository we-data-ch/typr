+++
title = "A replay starts from the tag"
status = "accepted"
date = "2026-11-05"
tags = ["release", "ci"]
docs = [".github/workflows/release.yml", "publish.nu"]
+++

## Context

A replay must rebuild exactly the released tree, not `develop`.

## Decision

All jobs run `actions/checkout` with `ref: ${{ needs.verify.outputs.tag }}`.

## Alternatives considered

Not recorded in the session notes of 2026-11-05.

## Consequences

A fix pushed after the tag is not included; moving the tag is ruled out (crates.io is irreversible, only *yank* exists). Replays serve **environment failures** (token, network, registry, runner); a code bug requires a new version, hence a new tag. `ship --resume` only concerns local orchestration interrupted **before** the tag.
