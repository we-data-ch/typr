<div align="center">

<img src="src/typr_carre.png" alt="TypR logo" width="250">

# TypR

**A typed superset of R** — static type checking, modules, sum types and
interfaces, compiled to idiomatic, readable R.

[![Downloads](https://img.shields.io/crates/d/typr)](https://crates.io/crates/typr)
[![Latest release](https://img.shields.io/github/v/release/we-data-ch/typr)](https://github.com/we-data-ch/typr/releases/latest)
[![CI](https://github.com/we-data-ch/typr/actions/workflows/ci.yml/badge.svg)](https://github.com/we-data-ch/typr/actions)
[![Docker Pulls](https://img.shields.io/docker/pulls/fabricehategekimana/typr)](https://hub.docker.com/r/fabricehategekimana/typr)
[![Open VSX](https://img.shields.io/open-vsx/v/wedata-ch.typr-language)](https://open-vsx.org/extension/wedata-ch/typr-language)
[![License](https://img.shields.io/github/license/we-data-ch/typr)](LICENSE)

[Documentation](https://we-data-ch.github.io/typr.github.io/) ·
[Playground](https://we-data-ch.github.io/typr-playground.github.io/) ·
[Blog](https://we-data-ch.github.io/typr.github.io/blog)

</div>

---

**Just add types.** TypR is a typed superset of R that compiles to
readable, stock R. No runtime, no new dependencies — just static
verification that catches wrong argument types, undocumented returns,
and silent coercions **before your code ever runs.**

<table>
<tr>
<td><strong>R today</strong></td>
<td><strong>TypR</strong></td>
</tr>
<tr>
<td>

```r
normalize <- function(x, na.rm = FALSE) {
  stopifnot(is.numeric(x), length(x) > 0)
  if (na.rm) x <- x[!is.na(x)]
  (x - mean(x)) / sd(x)
}
```

</td>
<td>

```r
let normalize <- fn(x: [num], na.rm: bool = false): [num] {
    if (na.rm) { x <- x[!is.na(x)] };
    (x - mean(x)) / sd(x)
};
```

</td>
</tr>
</table>

## Install

One-line install (from the [main site](https://we-data-ch.github.io/typr.github.io/)):

```bash
# Linux / macOS
curl -fsSL https://we-data-ch.github.io/typr.github.io/install/install.sh | sh

# Windows (PowerShell)
irm https://we-data-ch.github.io/typr.github.io/install/install.ps1 | iex
```

| Channel | Command |
|---|---|
| Cargo | `cargo install typr` |
| Binaries | [latest release](https://github.com/we-data-ch/typr/releases/latest) — Linux, macOS, Windows (x86_64 + aarch64) |
| Docker | `docker run --rm -it fabricehategekimana/typr:latest` |
| RStudio / Positron | `typr.runner_*.tar.gz` from the [latest release](https://github.com/we-data-ch/typr/releases/latest) (needs `typr` installed) |
| VS Code / Positron | search **TypR** in the Marketplace |
| Vim / Neovim | `typr-vim-*.tar.gz` from the [latest release](https://github.com/we-data-ch/typr/releases/latest), or a plugin manager — see [editors/vim](editors/vim) |

R dependencies of a TypR project are managed by [uvr](https://github.com/nbafrank/uvr), which
`typr new`/`typr use` call for you. It is not installed automatically; if it is missing, typr
prints the install command (`cargo install --git https://github.com/nbafrank/uvr`).

R itself, if missing, is installed on request with `typr setup-r` (rig in user mode, no admin
rights; `--version`, `--yes`, `--check`). Nothing is installed without that command.

Already installed with the install script? `typr upgrade` replaces the binary with the latest
release (`--check`, `--dry-run`, `--version vX.Y.Z`, `--channel beta`). Cargo, Homebrew and
Docker installs update through their own manager. See [install/README.md](install/README.md#mettre-à-jour).

All channels are published from the same tag and carry the same version number.
See [RELEASING.md](RELEASING.md).

## Usage

```bash
typr new my_package     # scaffold a project
typr check              # type-check without emitting
typr build              # transpile to R/
typr run                # build and run
typr test               # run testthat suites
typr document           # generate .Rd documentation
typr pkgdown            # build a documentation website
typr repl               # interactive session
typr tutor              # learn TypR step by step, like vimtutor
typr lsp                # language server (used by the editor extensions)
typr mcp                # MCP server (exposes the compiler to AI agents)
```

## MCP server

`typr mcp` runs an [MCP](https://modelcontextprotocol.io) server over stdio, giving AI
agents (Claude Code, Claude Desktop, etc.) direct access to the compiler — no shelling out
to `typr check`/`typr build` and parsing text output. Everything runs in-process: no
filesystem, no project directory, no `.typr_cache`.

Tools exposed today (see `crates/typr-mcp`):

| Tool | What it does |
|---|---|
| `check` | Type-checks TypR source, returns `{ok, diagnostics[{code, message}]}` with stable `T0xx`/`S0xx` codes |
| `build` | Same as `check`, plus the transpiled R code (`r_code`) — produced even when there are type errors |
| `schema` | Exports the source's typed data declarations as versioned JSON, with refinements and `#! gen` warnings |
| `explain` | Explains a diagnostic code and gives a minimal broken/fixed example |
| `docs_search` | Finds the relevant page on the online TypR documentation site |
| `tutor_lessons` / `tutor_lesson` / `tutor_check` / `tutor_hint` | The TypR tutor's lessons, graded by the compiler — the same course as `typr tutor` |

The server also offers a `tutor` **prompt**: pick it in your client (in Claude Code,
`/mcp__typr__tutor`) and the assistant becomes a tutor that walks you through the lessons,
grades your attempts without writing them for you, and points you to the documentation
pages each lesson opens onto.

Read-only resources provide the lexicon, operators, standard-library signatures, known
pitfalls, escape hatches, the R/TypR cheatsheet, the documentation index, and release notes.
They let an agent look up an unfamiliar token or idiom in the same MCP session instead of
guessing. `typr://release-notes` also lists what changed since the previous release, so a
client can explain why code that worked on an older TypR now behaves differently.

Point a client at the `typr` binary with the `mcp` argument. After `cargo install typr`,
`typr` is on `PATH`, so a client config (e.g. Claude Desktop's/Claude Code's `mcpServers`
block) just needs:

```json
{
  "mcpServers": {
    "typr": {
      "command": "typr",
      "args": ["mcp"]
    }
  }
}
```

Building from a local checkout instead of installing? Point `command` at
`target/debug/typr` (or `target/release/typr`) directly.

## Learning TypR: `typr tutor`

Like `vimtutor`, `typr tutor` teaches by doing: it creates a `typr-tutor/` folder holding
thirteen short lessons, each a TypR file whose comments explain and whose code you complete.
`typr tutor check` grades your answer with the compiler and, once it passes, lists the
documentation pages to read next. `typr tutor hint`, `list`, `reset N` and `solution N`
do what they say. No AI needed — and if you want one, the MCP server's `tutor` prompt runs
the same lessons. Lessons live in `crates/typr-mcp/data/tutor/`.

## Repository layout

```
crates/typr-core     type checking and transpilation
crates/typr-cli      command-line interface
crates/typr-lsp      language server
crates/typr-mcp      MCP server exposing the compiler to AI agents
crates/typr-wasm     WASM build powering the playground
editors/vscode       VS Code / Positron extension
editors/rstudio      RStudio addins (typr.runner)
editors/vim          Vim / Neovim plugin
docker/              container image
cases/               reproducible bug catalog (`typr case`)
```

## Contributing

`cases/` holds a numbered, reproducible catalog of past bugs with golden
outputs — the best entry point for understanding a behaviour is usually the case
that pinned it down. `cargo test --workspace` runs the suite.

## License

Apache-2.0
