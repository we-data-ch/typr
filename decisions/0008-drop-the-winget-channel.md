+++
title = "Drop the WinGet distribution channel"
status = "proposed"
date = "2026-10-30"
tags = ["release", "packaging"]
docs = ["RELEASING.md", "packaging/README.md"]
+++

> **Reconstructed draft, awaiting review.** Written after the fact from the sources below. Confirm with `typr decision status 0008 accepted`, or reject it if it misstates the choice.

## Context

The WinGet channel depended on a personal fork of `microsoft/winget-pkgs` kept in sync, and on external review. It failed the v0.6.2 release because of a stale fork (commit `d392ab5`).

## Decision

WinGet is removed. Windows is covered by the release archives, `install/install.ps1` and the Scoop bucket.

## Alternatives considered

- **Repairing the fork and keeping the channel.** Not chosen: the commit message treats the maintenance burden itself as the problem.

## Consequences

- Windows users who expect WinGet need another channel.
- `render.sh`, its tests and the schema validator now handle Scoop only.

## Revisions

- 2026-12-30: The Scoop bucket, cited here as covering Windows, is itself proposed for removal: see 0050-drop-the-scoop-distribution-channel. Windows is then covered by the release archives and install/install.ps1.
