+++
title = "Publish Linux and Windows without waiting for macOS"
status = "accepted"
date = "2026-12-30"
tags = ["release", "ci"]
docs = [".github/workflows/release.yml", "RELEASING.md"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

GitHub is short of macOS runners (actions/runner-images#15291). The `release` job waited for every binary, so a macOS job that never got a machine withheld the Linux and Windows binaries too, along with the Docker image, the RStudio package and the docs rebuild. The workflow also asked for a second macOS runner to audit the Homebrew formula, and `homebrew-audit.yml` for another one.

## Decision

- `release` depends only on the Linux and Windows builds. `release-macos` runs after `release` and `build-macos`: it attaches the macOS archives, then completes `checksums.txt`.
- `build-macos` is the only job that runs on macOS. It builds both targets on one runner.
- The Homebrew checks run on Ubuntu, where Homebrew is preinstalled, with `--os=all --arch=all` so that the macOS blocks of the formula are evaluated. The `brew` job waits for `release-macos`, because the formula needs the macOS checksums.

## Alternatives considered

- **Cross-compiling macOS from Linux.** It would need no macOS runner at all. Not chosen: it needs Apple's SDK and a non-native linker, and the binaries would never have run on a Mac before being published.
- **Letting `release` run when `build-macos` fails.** Not chosen: it would still wait for the macOS job to give up.

## Consequences

- A release can be public for a while without its macOS archives. During that time `install.sh` and `typr upgrade` fail on macOS for that version, and the tap serves the previous one.
- If no runner came, `gh run rerun <run-id> --failed` resumes at `build-macos`.
- `checksums.txt` is written twice. On a replay, `release` keeps the macOS lines that are already published.
- The formula is no longer loaded by Homebrew on a real Mac before it is pushed.

## Revisions

- 2026-12-30: Status proposed -> accepted.
