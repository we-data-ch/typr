In a project, `@pub let default <- fn(): Coords {...}` (no parameter) and `@pub let right <- [1, 0]`
are not S3 methods: they are only bound in the module env (`coords$default`), never at the
package top level. A `Test { ... }` block calling `default()` / `right` must therefore get a
preamble binding them from the test aliases (`default <- coords$.test_default`), otherwise
`devtools::test()` fails with "could not find function \"default\"".

Seen in framr: the test file had been overwritten by `typr build --test TypR/coords.ty` (a
single-file, StandAlone build: no module, so no preamble), and `typr test` then kept it because
the whole-project "up to date" short-circuit also applied to test builds.

Fix:
- `build_project_impl` (`crates/typr-cli/src/project.rs`): no short-circuit in test mode.
- `build_file` (same file): a single-file `--test` build is refused inside a project
  (`refuse_file_test_build_in_project`), pointing to `typr test`.
- Preamble: `to_r_module` in `crates/typr-core/src/processes/transpiling/mod.rs`.

Replayed with `test = true` (`typr build --test`): the rules target the generated test file,
so the case needs neither R nor devtools. The integration tests in
`crates/typr-cli/tests/incremental_builds.rs` cover the refusal and the stale-file rebuild.

Not covered here: `expect_equal` compares R attributes, so `default().move(right)` against a
bare `[1, 0]` still fails on the class (`Coords` vs integer); see the decision log.
