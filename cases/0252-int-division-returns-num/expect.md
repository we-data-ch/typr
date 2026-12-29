# `/` between two int returns num, as in R

`std_R.ty` declared `` @`/`: (int, int) -> int ``. R's `1L / 2L` is the double `0.5`, so the static type was wrong, and `int` satisfied an interface such as `Fractional`, `` { `/`: (Self, Self) -> Self } ``.

## What should happen

`a / b` on two `int` has type `num`, so `let r: num <- a / b` checks and `let r: int <- a / b` is refused. `int` no longer satisfies `Fractional`.

## Where

`crates/typr-cli/configs/std/std_R.ty`; `crates/typr-core/src/processes/rust_backend/mod.rs` for the Rust target.
