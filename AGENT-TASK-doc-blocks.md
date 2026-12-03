# Task for another agent: two failing `typr` blocks in the documentation

Delete this file when you are done. Do not commit it.

## Context

The documentation repo is `../typr.github.io` (Docusaurus). Read its `CLAUDE.md` first. Every
` ```typr ` block is compiled in isolation by `npm run check:examples` (it runs `typr check` on
each block), and CI blocks the build if one fails. Two blocks fail today. Both failed before
the ledger work, and neither is related to it.

```
docs/reference/interfaces.md:146   — type Combined <- Movable & Drawable;
docs/reference/types.md:187        — type Shape <- .Circle(num) | .Square(num);
                                      type Combined <- Movable & Drawable;
```

In both, the error is in the line `type Combined <- Movable & Drawable;` (see the output of
`npm run check:examples`, around `interfaces.md:147` and `types.md:189`). Most likely
`Movable` and `Drawable` are not defined in the block, because the checker compiles each block
alone.

## What to do

1. From `../typr.github.io`, run `npm run check:examples` and read the two failures in full.
   The `typr` binary it uses must be the one from this repo: `cargo build -p typr-cli` here
   first, and make sure the script picks `target/debug/typr` (see the script
   `scripts/check-typr-blocks.mjs` for how it finds the binary).
2. For each block pick **one** of three outcomes, as the checker's own message says:
   - fix it, by adding the missing definitions in a leading `# --- setup, ... ---` preamble so
     the block is self-contained (preferred, and the right one if the example is meant to
     compile);
   - mark it ` ```typr compile_fail ` if the compiler's refusal is what the block shows;
   - mark it ` ```typr noplayground ` if it is a fragment, never a complete program.
3. Before choosing, check `syntaxe.md` at the repo root: it is the authority on syntax. If the
   documented form (an intersection of interfaces) is not accepted by the compiler, say so in
   your report instead of rewriting the example to hide it.
4. Run `npm run check:examples` until it reports no failure, then `npm run build`
   (`onBrokenLinks` is `throw`, so a dead link fails it).

## Rules

- Edit only the two pages above. Do not touch `docs/howto/project-ledger.md`, `sidebars.ts`, or
  anything under `../typr.github.io/syntaxes/`.
- Do not commit, push or open a PR. The maintainer commits.
- Do not change the compiler to make the blocks pass. If you think the compiler is wrong, write
  down the repro in your report; bugs go in `cases/` (see `cases/README.md`), and that is the
  maintainer's call.
- Keep the French/English of each page as it is.

## Report back

Say, for each block: which outcome you chose and why, the final output of
`npm run check:examples` (the last 5 lines), and whether the build passed.
