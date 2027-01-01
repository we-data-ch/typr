`@pub let new <- fn(): Scene {...}` (no parameter) was transpiled with `#' @method new`,
which roxygen2 rejects ("@method must have at least 2 words, not 1").
A function without parameter cannot be an S3 method: no `@method` tag must be emitted.
Fix: `to_r_let` in `crates/typr-core/src/processes/transpiling/mod.rs`.
