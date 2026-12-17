# `head` and `tail` run under `typr run`

The generated `head.default` / `tail.default` reach the `utils` method through
`getS3method`. `load_module.R` does not attach `utils` to the code it sources,
so the call must be written `utils::getS3method`.

Code: `crates/typr-cli/src/r_name_lint.rs`.
