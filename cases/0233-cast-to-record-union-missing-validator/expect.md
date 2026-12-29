# A cast to a union of records has its validator

`v as! Pet`, with `type Pet <- Dog | Cat` over two record types, emits a call to `validate_Pet`, which is never defined: R stops with "could not find function". Unions of tags got their validator with case 0231; unions of records did not.

## What should happen

The program prints `done`: `v` is a valid `Dog`, so it is a valid `Pet`.

## Where

`Lang::to_r_alias`, `Type::Operator` branch, in `crates/typr-core/src/processes/transpiling/mod.rs`: a validator is only emitted for bare members (`validators::bare_check`) or tags (`tag_union_validator`).
