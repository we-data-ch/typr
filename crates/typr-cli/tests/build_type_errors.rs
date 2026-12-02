//! `typr build` must agree with `typr check`: a program with type errors
//! exits with code 1 and generates no R code.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

const ILL_TYPED: &str = "let a: int <- \"x\";\n";

fn scaffold(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("typr_build_errors_{}_{}", name, std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(dir.join("TypR")).unwrap();
    fs::create_dir_all(dir.join("R")).unwrap();
    fs::write(
        dir.join("DESCRIPTION"),
        "Package: builderrors\nVersion: 0.1.0\nTitle: Fixture\nDescription: Fixture.\nEncoding: UTF-8\n",
    )
    .unwrap();
    fs::write(dir.join("NAMESPACE"), "# empty\n").unwrap();
    fs::write(dir.join("TypR/main.ty"), ILL_TYPED).unwrap();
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

#[test]
fn project_build_fails_on_type_error() {
    let project = scaffold("project");
    // Twice: a failed build must not be remembered as up to date.
    for _ in 0..2 {
        let result = typr(&project, &["build"]);
        assert_eq!(result.status.code(), Some(1));
        assert!(!project.join("R/main.R").exists());
    }
    let _ = fs::remove_dir_all(&project);
}

#[test]
fn file_build_fails_on_type_error() {
    let project = scaffold("file");
    fs::write(project.join("script.ty"), ILL_TYPED).unwrap();
    let result = typr(&project, &["build", "script.ty"]);
    assert_eq!(result.status.code(), Some(1));
    assert!(!project.join("script.R").exists());
    let _ = fs::remove_dir_all(&project);
}
