+++
title = "Drop the Scoop distribution channel"
status = "accepted"
date = "2026-12-30"
tags = ["release", "packaging"]
docs = ["RELEASING.md", "packaging/README.md"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

The Scoop channel never delivered a version. `we-data-ch/scoop-bucket` holds only its initial `README.md`. In the v0.7.0 release run (47158597403), Scoop downloaded and extracted both the x86_64 and the aarch64 archives into the same directory, then `typr.exe` could not be started, and the job stopped before publishing. The probable cause is that the second archive overwrote the first. The documentation site nevertheless advertised `scoop install typr`.

## Decision

The Scoop channel is removed: the `scoop` job of `release.yml`, the `packaging-win` job of `ci.yml`, the generator, templates and tests under `packaging/`, and the installation instructions. Windows is covered by the release archives and `install/install.ps1`. Homebrew stays.

`typr upgrade` keeps detecting a binary located under `scoop/apps/typr/`, so decision 0043 is unchanged.

## Alternatives considered

- **Fixing the manifest.** Not chosen: `install.ps1` already covers Windows, and the channel adds a repository, a token and two CI jobs to maintain.
- **Removing Homebrew as well.** Not chosen: the tap works and serves 0.7.0. `typr upgrade` refuses a binary managed by Homebrew, so its users depend on the tap for updates.

## Consequences

- One token (`SCOOP_BUCKET_TOKEN`) and one repository (`we-data-ch/scoop-bucket`) are no longer used and can be deleted.
- Windows users who want a package manager have none. Reopen if there is demand for one.

## Revisions

- 2026-12-30: Status proposed -> accepted.
