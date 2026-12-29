# A module can export a union alias

A module with `@pub type Side <- Left | Right` stops in R with "object 'Side' not found".

## What should happen

The program prints `union alias ok`.

## Where

The module emission in `crates/typr-core/src/processes/transpiling/mod.rs` writes `Mix$Side <- Side` for every public alias except interfaces. A union alias has no R constructor either, so `Side` is never defined.
