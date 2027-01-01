+++
title = "typr upgrade replaces the binary unless it is managed elsewhere"
status = "accepted"
date = "2026-12-02"
tags = ["release"]
docs = ["crates/typr-cli/src/cli.rs", "install/README.md"]
+++

## Context

Binaries installed by `install/install.sh` (or `install.ps1`) have no way to update themselves: the script must be rerun. The other channels (Cargo, Homebrew, Scoop, mise, asdf, Docker) have their own manager, which keeps track of the installed version. Work plan: `update.md`.

## Decision

`typr upgrade` is an **explicit** command: `typr` never checks for updates in the background. It only reads published releases (`we-data-ch/typr`), and takes the release's `checksums.txt` as the source of truth for the SHA-256 (the GitHub API `digest` is also checked when present). It atomically replaces only the binary that was invoked (the symlink target if applicable), after confirmation (`--yes` for CI), without ever elevating privileges. By default it refuses a binary managed by Cargo, Homebrew, Scoop, mise, asdf or Docker, or a `target/` build, and prints the manager's command; `--force` overrides that refusal with a warning.

## Alternatives considered

- Automatic checking at startup: an unrequested network call, contrary to the principle "`typr` never installs anything silently" (rig RFC).
- A self-update crate (`self_update`, `reqwest`): a full HTTP stack, whereas `setup-r` already chose `curl` and `tar`.
- Replacing any binary without looking at where it comes from: silently breaks package managers' state.

## Consequences

A single source of truth shared with `install.sh`, Homebrew and Scoop (`checksums.txt`). Binaries ≤ 0.6.2 must be installed once by the script before they can update themselves. No signature: the SHA-256 comes from the same release as the archive. Reopen if a signature (minisign, cosign, attestation) is added to the release.
