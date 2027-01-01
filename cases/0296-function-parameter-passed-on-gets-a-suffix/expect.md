`inner` is a parameter of `forward`, so the call must be emitted as `apply_to(val, inner)`. It is emitted as `apply_to(val, inner.integer)`, and R stops with `object 'inner.integer' not found`.

Lead: `Var::display_type` (`crates/typr-core/src/components/language/var.rs`) adds the S3 suffix to any name whose context entry carries a type. `ArgumentType::to_var` gives one to function parameters, so they look like top-level methods.
