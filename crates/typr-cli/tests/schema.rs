//! `typr schema` (T3 of `plan-typr.md`, decisions 0040 and 0041): the JSON
//! export of a file's type declarations.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn schema(dir: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_typr"))
        .current_dir(dir)
        .arg("schema")
        .args(args)
        .output()
        .expect("typr runs")
}

fn project(name: &str, source: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("typr-schema-{name}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(dir.join("TypR")).unwrap();
    std::fs::write(dir.join("TypR/main.ty"), source).unwrap();
    dir
}

/// The format is a contract with external tools. After a deliberate change,
/// regenerate with `typr schema crates/typr-cli/tests/data/schema.ty` and bump
/// `SCHEMA_VERSION` if a consumer could break. Keep `@COMPILER_VERSION@` in place
/// of the version, which changes at every release.
#[test]
fn the_export_is_stable() {
    let dir = project("stable", include_str!("data/schema.ty"));
    let output = schema(&dir, &["--json", "TypR/main.ty"]);
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        include_str!("data/schema.json").replace("@COMPILER_VERSION@", env!("CARGO_PKG_VERSION"))
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn without_a_file_the_project_entry_is_exported() {
    let dir = project("entry", "type Ligne <- list { qte: int };\n");
    let output = schema(&dir, &[]);
    assert!(output.status.success());
    assert!(String::from_utf8_lossy(&output.stdout).contains("\"Ligne\""));
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn a_type_error_stops_the_export() {
    let dir = project("error", "type Ligne <- list { qte: int };\nlet a: int <- \"x\";\n");
    let output = schema(&dir, &[]);
    assert_eq!(output.status.code(), Some(1));
    assert!(output.stdout.is_empty(), "no partial schema on failure");
    std::fs::remove_dir_all(dir).unwrap();
}

/// Annotations that cite an unknown column and an unknown law (T4): located
/// warnings on stderr, from `schema`, `check` and `build`, none of which fail.
#[test]
fn a_bad_annotation_warns_without_failing() {
    let dir = project("warnings", "mod ventes;\n");
    std::fs::write(
        dir.join("TypR/ventes.ty"),
        "# Une donnée accentuée avant l'annotation.\n\
         #! gen qty: poisson(3)\n\
         #! gen qte: gamma(2)\n\
         #! gen prix ~ qte2: normale(0, 1)\n\
         @pub type Vente <- dataframe[#N]{ qte: int, prix: num };\n",
    )
    .unwrap();
    for args in [
        &["schema"][..],
        &["check", "TypR/main.ty"][..],
        &["build", "TypR/main.ty"][..],
    ] {
        let output = Command::new(env!("CARGO_BIN_EXE_typr"))
            .current_dir(&dir)
            .args(args)
            .output()
            .expect("typr runs");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "{args:?}: {stderr}");
        for expected in ["T059", "T060", "ventes.ty:2:1", "ventes.ty:3:1", "ventes.ty:4:1"] {
            assert!(stderr.contains(expected), "{args:?} misses {expected}: {stderr}");
        }
    }
    // The export keeps every line, as written.
    let stdout = schema(&dir, &[]).stdout;
    assert!(String::from_utf8_lossy(&stdout).contains("qty: poisson(3)"));
    std::fs::remove_dir_all(dir).unwrap();
}
