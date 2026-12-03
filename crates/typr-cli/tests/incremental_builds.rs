//! Integration tests for the incremental build of `typr build` (project mode).
//!
//! Each test scaffolds a minimal multi-module TypR package in a temp
//! directory and drives the real `typr` binary as a subprocess
//! (`CARGO_BIN_EXE_typr`), mirroring how `typr case run` replays projects.
//!
//! The whole-project short-circuit ("Project up to date") only engages once
//! `devtools::document` has succeeded, so assertions that depend on it are
//! gated on devtools being installed — environments without R/devtools still
//! exercise the write-if-changed and cache-invalidation paths.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::time::SystemTime;

const MAIN_TY: &str = "mod helper;\nuse helper::*;\n\nlet x <- add_one(1);\n";
const HELPER_TY: &str = "@pub let add_one <- fn(a: int): int { a + 1 };\n";

fn scaffold_project(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("typr_incr_{}_{}", name, std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(dir.join("TypR")).unwrap();
    fs::create_dir_all(dir.join("R")).unwrap();
    fs::create_dir_all(dir.join("man")).unwrap();
    fs::write(
        dir.join("DESCRIPTION"),
        "Package: incrtest\nVersion: 0.1.0\nTitle: Incremental Build Test\n\
         Description: Fixture for incremental build tests.\nAuthor: test\n\
         Maintainer: test <test@test.test>\nLicense: MIT\nEncoding: UTF-8\n",
    )
    .unwrap();
    fs::write(dir.join("NAMESPACE"), "# empty\n").unwrap();
    fs::write(dir.join("TypR/main.ty"), MAIN_TY).unwrap();
    fs::write(dir.join("TypR/helper.ty"), HELPER_TY).unwrap();
    dir
}

fn typr(project: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_typr"))
        .args(args)
        .current_dir(project)
        .output()
        .expect("failed to run typr binary")
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

fn devtools_available() -> bool {
    Command::new("R")
        .args(["-e", "quit(status = !requireNamespace('devtools', quietly = TRUE))"])
        .output()
        .map(|o| o.status.success())
        .unwrap_or(false)
}

fn mtime(path: &Path) -> SystemTime {
    fs::metadata(path).unwrap().modified().unwrap()
}

#[test]
fn second_build_is_incremental() {
    let project = scaffold_project("second_build");

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "first build failed: {:?}", first);
    assert!(project.join("R/main.R").exists());
    assert!(project.join("R/helper.R").exists());
    assert!(
        project.join(".typr_cache/manifest.json").exists(),
        "manifest should be written after a successful build"
    );

    let main_r_mtime = mtime(&project.join("R/main.R"));
    let second = typr(&project, &["build"]);
    assert!(second.status.success(), "second build failed: {:?}", second);

    // Unchanged outputs must keep their mtime (write-if-changed), whether
    // the build short-circuited or ran the full pipeline.
    assert_eq!(
        main_r_mtime,
        mtime(&project.join("R/main.R")),
        "R/main.R was rewritten although nothing changed"
    );

    if devtools_available() {
        assert!(
            stdout(&second).contains("Project up to date"),
            "second build should short-circuit, got stdout: {}",
            stdout(&second)
        );
    }

    let _ = fs::remove_dir_all(&project);
}

#[test]
fn test_build_includes_unimported_modules_with_test_blocks() {
    let project = scaffold_project("test_discovery");
    fs::write(
        project.join("TypR/orphan.ty"),
        "mod helper;\nTest { let result <- 42; }\n",
    )
    .unwrap();

    let normal = typr(&project, &["build"]);
    assert!(normal.status.success(), "normal build failed: {:?}", normal);
    assert!(
        !project.join("tests/testthat/test-orphan.R").exists(),
        "normal builds must not discover tests in unimported modules"
    );
    assert!(
        !project.join("R/orphan.R").exists(),
        "normal builds must not compile unimported test modules"
    );

    let built = typr(&project, &["build", "--test"]);
    assert!(built.status.success(), "test build failed: {:?}", built);
    assert!(
        project.join("tests/testthat/test-orphan.R").exists(),
        "test build should emit testthat files for unimported modules"
    );
    assert!(
        project.join("R/orphan.R").exists(),
        "test build should compile the module into the package R/ directory"
    );

    fs::write(project.join("TypR/late_test.ty"), "Test { let result <- 43; }\n").unwrap();
    let rebuilt = typr(&project, &["build", "--test"]);
    assert!(rebuilt.status.success(), "subsequent test build failed: {:?}", rebuilt);
    assert!(
        project.join("tests/testthat/test-late_test.R").exists(),
        "test builds must discover newly added test modules despite an existing manifest"
    );

    let _ = fs::remove_dir_all(&project);
}

const COORDS_TY: &str = "@pub\ntype Coords <- [2, int];\n\n\
@pub\nlet default <- fn(): Coords { [0, 0] };\n\n\
@pub\nlet right <- [1, 0];\n\n\
@pub\nlet move <- fn(self: Coords, other: Coords): Coords { self + other };\n\n\
Test {\n\ttest_that(\"Move works\", {\n\t\tlet center <- default();\n\t\tcenter.move(right);\n\t});\n}\n";

#[test]
fn test_build_binds_non_method_members_in_test_files() {
    // `default` (zero-parameter fn) and `right` (plain value) are not S3
    // methods: they only live in the module env, so the generated test file
    // must bind them from `coords$.test_<name>` or testthat cannot find them.
    let project = scaffold_project("test_preamble");
    fs::write(project.join("TypR/coords.ty"), COORDS_TY).unwrap();

    // A stale test file without preamble (as an older single-file build left
    // behind) must be regenerated, even with an up-to-date manifest.
    let first = typr(&project, &["build", "--test"]);
    assert!(first.status.success(), "test build failed: {:?}", first);
    let test_file = project.join("tests/testthat/test-coords.R");
    fs::write(&test_file, "test_that(\"stale\", { default() })\n").unwrap();

    let rebuilt = typr(&project, &["build", "--test"]);
    assert!(rebuilt.status.success(), "test rebuild failed: {:?}", rebuilt);
    let content = fs::read_to_string(&test_file).unwrap();
    assert!(
        content.contains("default <- coords$`.test_default`"),
        "zero-parameter fn must be bound in the test file: {content}"
    );
    assert!(
        content.contains("right <- coords$`.test_right`"),
        "plain @pub value must be bound in the test file: {content}"
    );

    let _ = fs::remove_dir_all(&project);
}

#[test]
fn single_file_test_build_is_refused_in_a_project() {
    let project = scaffold_project("file_test_build");
    fs::write(project.join("TypR/coords.ty"), COORDS_TY).unwrap();

    let out = typr(&project, &["build", "--test", "TypR/coords.ty"]);
    assert!(
        !out.status.success(),
        "single-file test build must fail in a project: {:?}",
        out
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        stderr.contains("typr test"),
        "error should point to `typr test`: {stderr}"
    );
    assert!(
        !project.join("tests/testthat/test-coords.R").exists(),
        "a refused build must not write test files"
    );
    assert!(
        !project.join("coords.R").exists(),
        "a refused build must not write R files"
    );

    // Outside a project, single-file test builds keep working.
    let _ = fs::remove_file(project.join("DESCRIPTION"));
    let standalone = typr(&project, &["build", "--test", "TypR/coords.ty"]);
    assert!(
        standalone.status.success(),
        "standalone test build failed: {:?}",
        standalone
    );

    let _ = fs::remove_dir_all(&project);
}

#[test]
fn no_incremental_forces_full_rebuild() {
    let project = scaffold_project("no_incremental");

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "first build failed: {:?}", first);

    let forced = typr(&project, &["build", "--no-incremental"]);
    assert!(forced.status.success(), "forced build failed: {:?}", forced);
    assert!(
        !stdout(&forced).contains("Project up to date"),
        "--no-incremental must never short-circuit"
    );
    // The full pipeline ran: its completion message is printed.
    assert!(
        stdout(&forced).contains("R code successfully generated"),
        "expected full pipeline output, got: {}",
        stdout(&forced)
    );

    let _ = fs::remove_dir_all(&project);
}

#[test]
fn checked_mode_invalidates_cache() {
    let project = scaffold_project("checked_mode");

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "first build failed: {:?}", first);
    // add_one's own `a: int` param/`: int` return are checked at its
    // *definition* site (R/helper.R), not at main.ty's unannotated call site.
    let helper_r = fs::read_to_string(project.join("R/helper.R")).unwrap();
    assert!(
        !helper_r.contains("typr_assert_type"),
        "a plain build must not emit checked-mode assertions, got: {}",
        helper_r
    );

    // Switching to --checked must not reuse a manifest written without it,
    // and must emit runtime assertions in the regenerated R.
    let checked = typr(&project, &["build", "--checked"]);
    assert!(checked.status.success(), "checked build failed: {:?}", checked);
    assert!(
        !stdout(&checked).contains("Project up to date"),
        "switching --checked must never short-circuit off a non-checked manifest"
    );
    let checked_helper_r = fs::read_to_string(project.join("R/helper.R")).unwrap();
    assert!(
        checked_helper_r.contains("typr_assert_type"),
        "checked build should emit typr_assert_type, got: {}",
        checked_helper_r
    );

    // And switching back off must invalidate again rather than reusing the
    // checked manifest.
    let back_off = typr(&project, &["build"]);
    assert!(back_off.status.success(), "back-off build failed: {:?}", back_off);
    assert!(
        !stdout(&back_off).contains("Project up to date"),
        "switching off --checked must never short-circuit off a checked manifest"
    );
    let back_off_helper_r = fs::read_to_string(project.join("R/helper.R")).unwrap();
    assert!(
        !back_off_helper_r.contains("typr_assert_type"),
        "build without --checked should not emit assertions, got: {}",
        back_off_helper_r
    );

    let _ = fs::remove_dir_all(&project);
}

#[test]
fn source_change_invalidates_cache() {
    let project = scaffold_project("source_change");

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "first build failed: {:?}", first);

    // Touching a module file must invalidate the whole-project skip and
    // propagate to the generated R.
    fs::write(
        project.join("TypR/helper.ty"),
        "@pub let add_one <- fn(a: int): int { a + 2 };\n",
    )
    .unwrap();

    let second = typr(&project, &["build"]);
    assert!(second.status.success(), "rebuild failed: {:?}", second);
    assert!(
        !stdout(&second).contains("Project up to date"),
        "a changed module must trigger a rebuild"
    );
    let helper_r = fs::read_to_string(project.join("R/helper.R")).unwrap();
    assert!(
        helper_r.contains("+ 2"),
        "rebuilt R/helper.R should reflect the new source, got: {}",
        helper_r
    );

    let _ = fs::remove_dir_all(&project);
}

#[test]
fn tampered_output_invalidates_cache() {
    let project = scaffold_project("output_tamper");

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "first build failed: {:?}", first);
    let original = fs::read_to_string(project.join("R/helper.R")).unwrap();

    fs::write(project.join("R/helper.R"), "# tampered\n").unwrap();

    let second = typr(&project, &["build"]);
    assert!(second.status.success(), "rebuild failed: {:?}", second);
    assert!(
        !stdout(&second).contains("Project up to date"),
        "a modified output must trigger a rebuild"
    );
    assert_eq!(
        fs::read_to_string(project.join("R/helper.R")).unwrap(),
        original,
        "the rebuild should restore the generated file"
    );

    let _ = fs::remove_dir_all(&project);
}

/// All `.R` files of a project's `R/` directory, as sorted (name, content)
/// pairs, for byte-level comparison between two builds.
fn r_dir_contents(project: &Path) -> Vec<(String, String)> {
    let mut entries: Vec<(String, String)> = fs::read_dir(project.join("R"))
        .unwrap()
        .flatten()
        .filter_map(|e| {
            let name = e.file_name().to_string_lossy().into_owned();
            if !name.ends_with(".R") {
                return None;
            }
            let content = fs::read_to_string(e.path()).ok()?;
            Some((name, content))
        })
        .collect();
    entries.sort();
    entries
}

/// Stage 3 keystone: a warm rebuild that replays unchanged modules from the
/// per-module cache must produce R output byte-identical to a clean
/// `--no-incremental` build of the same sources.
#[test]
fn module_cache_output_is_byte_identical_to_clean_build() {
    let project = scaffold_project("module_cache_identical");
    // Two independent modules so one can hit the cache while the other is
    // re-typed.
    fs::write(
        project.join("TypR/main.ty"),
        "mod helper;\nmod second;\nuse helper::*;\nuse second::*;\n\nlet x <- add_one(1);\nlet y <- twice(2.0);\n",
    )
    .unwrap();
    fs::write(
        project.join("TypR/second.ty"),
        "@pub let twice <- fn(a: num): num { a * 2.0 };\n",
    )
    .unwrap();

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "cold build failed: {:?}", first);
    assert!(
        stdout(&first).contains("0 from cache, 2 type-checked"),
        "cold build should type-check both modules, got: {}",
        stdout(&first)
    );

    // Same-line body edit in `second` — `helper` (typed before it) must hit.
    fs::write(
        project.join("TypR/second.ty"),
        "@pub let twice <- fn(a: num): num { a * 2.5 };\n",
    )
    .unwrap();
    let warm = typr(&project, &["build"]);
    assert!(warm.status.success(), "warm rebuild failed: {:?}", warm);
    assert!(
        stdout(&warm).contains("1 from cache, 1 type-checked"),
        "helper should be replayed from the module cache, got: {}",
        stdout(&warm)
    );

    // Clean build of the exact same (modified) sources in a fresh project.
    let reference = scaffold_project("module_cache_reference");
    fs::copy(project.join("TypR/main.ty"), reference.join("TypR/main.ty")).unwrap();
    fs::copy(project.join("TypR/helper.ty"), reference.join("TypR/helper.ty")).unwrap();
    fs::copy(project.join("TypR/second.ty"), reference.join("TypR/second.ty")).unwrap();
    let clean = typr(&reference, &["build", "--no-incremental"]);
    assert!(clean.status.success(), "clean build failed: {:?}", clean);

    assert_eq!(
        r_dir_contents(&project),
        r_dir_contents(&reference),
        "warm incremental output must be byte-identical to a clean build"
    );

    let _ = fs::remove_dir_all(&project);
    let _ = fs::remove_dir_all(&reference);
}

#[test]
fn clean_removes_cache_dir() {
    let project = scaffold_project("clean_cache");

    let first = typr(&project, &["build"]);
    assert!(first.status.success(), "first build failed: {:?}", first);
    assert!(project.join(".typr_cache").exists());

    let cleaned = typr(&project, &["clean"]);
    assert!(cleaned.status.success(), "clean failed: {:?}", cleaned);
    assert!(
        !project.join(".typr_cache").exists(),
        "typr clean must remove the incremental cache"
    );

    let _ = fs::remove_dir_all(&project);
}
