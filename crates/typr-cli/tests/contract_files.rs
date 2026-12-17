//! `typr check <file>` and the contract files of `spec/` (rfcs/0037-project-ledger.md): a file
//! of `TypR/` sees the contract's types, and a contract file is checked as a contract (its
//! tests see every promise), not as code that has to define what it promises.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

fn scaffold(name: &str, main: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("typr_contract_files_{}_{}", name, std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(dir.join("TypR")).unwrap();
    fs::create_dir_all(dir.join("spec")).unwrap();
    fs::write(
        dir.join("DESCRIPTION"),
        "Package: contracts\nVersion: 0.1.0\nTitle: Fixture\nDescription: Fixture.\nEncoding: UTF-8\n",
    )
    .unwrap();
    fs::write(dir.join("NAMESPACE"), "# empty\n").unwrap();
    fs::write(
        dir.join("spec/dist.spec.ty"),
        "type Meters <- int;\n@distance: (Meters, Meters) -> int;\n",
    )
    .unwrap();
    fs::write(dir.join("TypR/main.ty"), main).unwrap();
    dir
}

fn typr(project: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_typr"))
        .args(args)
        .current_dir(project)
        .env("TYPR_SKIP_R_DEPS_CHECK", "1")
        .output()
        .expect("failed to run typr binary")
}

fn text(output: &Output) -> String {
    format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )
}

const CONFORMING: &str = "let distance <- fn(a: Meters, b: Meters): int { a + b };\n";

#[test]
fn a_typr_file_checked_alone_sees_the_contract_types() {
    let project = scaffold("typr_file", CONFORMING);
    fs::write(
        project.join("TypR/geo.ty"),
        "let keep <- fn(a: Meters): Meters { a };\n",
    )
    .unwrap();
    for file in ["TypR/main.ty", "TypR/geo.ty"] {
        let result = typr(&project, &["check", file]);
        assert_eq!(result.status.code(), Some(0), "{file}: {}", text(&result));
    }
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn a_typr_file_redeclaring_a_contract_type_fails() {
    let project = scaffold("redeclared", &format!("type Meters <- int;\n{CONFORMING}"));
    let result = typr(&project, &["check", "TypR/main.ty"]);
    assert_eq!(result.status.code(), Some(1), "{}", text(&result));
    assert!(
        text(&result).contains("already declared by a contract file"),
        "{}",
        text(&result)
    );
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn a_contract_file_is_checked_before_the_code_exists() {
    let project = scaffold("before_code", "print(\"nothing yet\");\n");
    fs::write(
        project.join("spec/area.spec.ty"),
        "@area: (Meters) -> int;\nTest {\n  let d <- distance(1, 2);\n  let a <- area(3);\n}\n",
    )
    .unwrap();
    let result = typr(&project, &["check", "spec/area.spec.ty"]);
    let out = text(&result);
    assert_eq!(result.status.code(), Some(0), "{out}");
    assert!(!out.contains("not defined in this scope"), "{out}");
    assert!(out.contains("does not conform to it yet"), "{out}");
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn a_contract_file_with_a_body_fails() {
    let project = scaffold("body", CONFORMING);
    fs::write(
        project.join("spec/bad.spec.ty"),
        "let helper <- fn(a: int): int { a };\n",
    )
    .unwrap();
    let result = typr(&project, &["check", "spec/bad.spec.ty"]);
    assert_eq!(result.status.code(), Some(1), "{}", text(&result));
    assert!(
        text(&result).contains("is defined in a contract file"),
        "{}",
        text(&result)
    );
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn a_project_without_typr_main_is_a_clean_error() {
    let project = scaffold("no_main", CONFORMING);
    fs::remove_file(project.join("TypR/main.ty")).unwrap();
    let result = typr(&project, &["check"]);
    let out = text(&result);
    assert_eq!(result.status.code(), Some(1), "{out}");
    assert!(!out.contains("panicked"), "{out}");
    assert!(out.contains("no TypR/main.ty"), "{out}");
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn an_import_in_a_contract_file_is_t067_not_a_module_of_typr() {
    let project = scaffold("import", CONFORMING);
    fs::write(
        project.join("spec/circle.spec.ty"),
        "mod position;\nuse position::Position;\ntype Circle <- list { id: char };\n",
    )
    .unwrap();
    let result = typr(&project, &["check", "spec/circle.spec.ty"]);
    let out = text(&result);
    assert_eq!(result.status.code(), Some(1), "{out}");
    assert!(!out.contains("panicked"), "{out}");
    assert!(out.contains("imports a module in a contract file"), "{out}");
    // The project check reports it too, instead of reading TypR/position.ty.
    let result = typr(&project, &["check"]);
    let out = text(&result);
    assert_eq!(result.status.code(), Some(1), "{out}");
    assert!(!out.contains("panicked"), "{out}");
    assert!(out.contains("imports a module in a contract file"), "{out}");
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn a_broken_contract_file_does_not_sink_the_others() {
    let project = scaffold("broken", CONFORMING);
    fs::write(project.join("spec/broken.spec.ty"), "type <- ;;\n").unwrap();
    fs::write(project.join("spec/other.spec.ty"), "mod nothing;\n").unwrap();
    let result = typr(&project, &["check", "spec/dist.spec.ty"]);
    let out = text(&result);
    assert_eq!(result.status.code(), Some(0), "{out}");
    assert!(out.contains("broken.spec.ty does not parse"), "{out}");
    let _ = fs::remove_dir_all(&project);
}
