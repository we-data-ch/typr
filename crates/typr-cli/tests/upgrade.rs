//! `typr upgrade` end to end, against a local HTTP server standing in for
//! GitHub (no network). Each scenario runs a hard link (or copy) of the test
//! binary placed in a fake home, never the real `CARGO_BIN_EXE_typr`.
//!
//! Each scenario holds the debug binary (about 290 MB) in memory several times:
//! in parallel they would take more than 4 GB. `Fixture` therefore holds a lock
//! (`SERIAL`), so they run one at a time whatever `--test-threads` says.
#![cfg(unix)]

use std::collections::HashMap;
use std::io::{BufRead, BufReader, Write};
use std::net::TcpListener;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use typr_cli::download::sha256_file;
use typr_cli::upgrade::release::{asset_name, current_triple};

const CURRENT: &str = env!("CARGO_PKG_VERSION");
const NEW: &str = "9.9.9";

type Routes = HashMap<String, (u16, Vec<u8>)>;

/// Serve `routes` on 127.0.0.1 until the test process ends; returns the base URL.
fn serve(routes: Routes) -> String {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let addr = listener.local_addr().unwrap();
    let routes = Arc::new(routes);
    std::thread::spawn(move || {
        for stream in listener.incoming().flatten() {
            let routes = Arc::clone(&routes);
            std::thread::spawn(move || {
                let mut reader = BufReader::new(&stream);
                let mut request = String::new();
                if reader.read_line(&mut request).is_err() {
                    return;
                }
                let mut line = String::new();
                while reader.read_line(&mut line).map(|n| n > 2).unwrap_or(false) {
                    line.clear();
                }
                let path = request.split_whitespace().nth(1).unwrap_or("/").to_string();
                let (status, body) = routes
                    .get(&path)
                    .cloned()
                    .unwrap_or((404, br#"{"message":"Not Found"}"#.to_vec()));
                let mut s = &stream;
                let _ = write!(
                    s,
                    "HTTP/1.1 {status} X\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",
                    body.len()
                );
                let _ = s.write_all(&body);
            });
        }
    });
    format!("http://{addr}")
}

static N: AtomicUsize = AtomicUsize::new(0);

/// One live `Fixture` at a time: see the memory note at the top of the file.
static SERIAL: Mutex<()> = Mutex::new(());

struct Fixture {
    root: PathBuf,
    exe: PathBuf,
    original: Vec<u8>,
    /// Last field, so it is released after `original` is freed.
    _serial: MutexGuard<'static, ()>,
}

impl Fixture {
    /// A fake home with the test binary at `<home>/<rel>`.
    fn new(rel: &str) -> Fixture {
        // A failed test poisons the lock; that must not fail the others.
        let serial = SERIAL.lock().unwrap_or_else(PoisonError::into_inner);
        let root = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(format!(
            "upgrade-{}-{}",
            std::process::id(),
            N.fetch_add(1, Ordering::SeqCst)
        ));
        let _ = std::fs::remove_dir_all(&root);
        let exe = root.join("home").join(rel);
        std::fs::create_dir_all(exe.parent().unwrap()).unwrap();
        let src = env!("CARGO_BIN_EXE_typr");
        if std::fs::hard_link(src, &exe).is_err() {
            std::fs::copy(src, &exe).unwrap();
        }
        let original = std::fs::read(&exe).unwrap();
        Fixture {
            root,
            exe,
            original,
            _serial: serial,
        }
    }

    fn run(&self, base: &str, args: &[&str]) -> Output {
        Command::new(&self.exe)
            .arg("upgrade")
            .args(args)
            .env("HOME", self.root.join("home"))
            .env_remove("TYPR_INSTALL_DIR")
            .env("TYPR_UPGRADE_API_BASE", base)
            .env("TYPR_UPGRADE_DOWNLOAD_BASE", format!("{base}/dl"))
            .env("TYPR_UPGRADE_REPO", "we-data-ch/typr")
            .output()
            .unwrap()
    }

    fn unchanged(&self) -> bool {
        std::fs::read(&self.exe).unwrap() == self.original
    }

    fn dir_entries(&self) -> Vec<String> {
        let mut v: Vec<String> = std::fs::read_dir(self.exe.parent().unwrap())
            .unwrap()
            .flatten()
            .map(|e| e.file_name().to_string_lossy().into_owned())
            .collect();
        v.sort();
        v
    }

    /// A `.tar.gz` holding `files` (name, content), built with `tar`.
    fn archive(&self, files: &[(&str, &str)]) -> Vec<u8> {
        let dir = self.root.join(format!("archive-{}", N.fetch_add(1, Ordering::SeqCst)));
        std::fs::create_dir_all(&dir).unwrap();
        for (name, content) in files {
            let p = dir.join(name);
            std::fs::write(&p, content).unwrap();
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&p, std::fs::Permissions::from_mode(0o755)).unwrap();
        }
        let out = self.root.join("a.tar.gz");
        let names: Vec<&str> = files.iter().map(|(n, _)| *n).collect();
        let st = Command::new("tar")
            .arg("-czf")
            .arg(&out)
            .arg("-C")
            .arg(&dir)
            .args(&names)
            .status()
            .unwrap();
        assert!(st.success());
        std::fs::read(&out).unwrap()
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.root);
    }
}

fn fake_typr(version: &str) -> String {
    format!("#!/bin/sh\necho \"typr-cli {version}\"\n")
}

fn hex(bytes: &[u8], scratch: &Path) -> String {
    std::fs::write(scratch, bytes).unwrap();
    sha256_file(scratch).unwrap()
}

/// GitHub-like routes for one release `tag` holding `archive`, listed in
/// `checksums.txt` with `sum` (the archive's real hash unless overridden).
fn release_routes(f: &Fixture, tag: &str, archive: &[u8], sum: Option<String>) -> Routes {
    let asset = asset_name(tag, &current_triple().unwrap(), std::env::consts::OS);
    let sum = sum.unwrap_or_else(|| hex(archive, &f.root.join("sum")));
    let json = format!(
        r#"{{"tag_name":"{tag}","prerelease":false,"assets":[{{"name":"{asset}"}},{{"name":"checksums.txt"}}]}}"#
    );
    let mut r = Routes::new();
    r.insert(
        "/repos/we-data-ch/typr/releases/latest".into(),
        (200, json.clone().into_bytes()),
    );
    r.insert(
        format!("/repos/we-data-ch/typr/releases/tags/{tag}"),
        (200, json.into_bytes()),
    );
    r.insert(
        format!("/dl/{tag}/checksums.txt"),
        (
            200,
            format!("{sum}  {asset}\n{}  other.zip\n", "0".repeat(64)).into_bytes(),
        ),
    );
    r.insert(format!("/dl/{tag}/{asset}"), (200, archive.to_vec()));
    r
}

fn text(o: &Output) -> String {
    format!(
        "{}{}",
        String::from_utf8_lossy(&o.stdout),
        String::from_utf8_lossy(&o.stderr)
    )
}

#[test]
fn upgrades_and_cleans_up() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let base = serve(release_routes(&f, &tag, &f.archive(&[("typr", &fake_typr(NEW))]), None));
    let o = f.run(&base, &["--yes"]);
    assert_eq!(o.status.code(), Some(0), "{}", text(&o));
    assert!(text(&o).contains("SHA-256 verified"), "{}", text(&o));
    assert_eq!(std::fs::read_to_string(&f.exe).unwrap(), fake_typr(NEW));
    assert_eq!(f.dir_entries(), vec!["typr"], "no temporary file left");
    let v = Command::new(&f.exe).arg("--version").output().unwrap();
    assert_eq!(String::from_utf8_lossy(&v.stdout).trim(), format!("typr-cli {NEW}"));
}

#[test]
fn up_to_date_does_nothing() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{CURRENT}");
    let base = serve(release_routes(&f, &tag, b"unused", None));
    let o = f.run(&base, &["--yes"]);
    assert_eq!(o.status.code(), Some(0), "{}", text(&o));
    assert!(text(&o).contains("up to date"), "{}", text(&o));
    assert!(f.unchanged());
}

#[test]
fn check_reports_without_writing() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let base = serve(release_routes(&f, &tag, b"unused", None));
    let before = f.dir_entries();
    let o = f.run(&base, &["--check"]);
    assert_eq!(o.status.code(), Some(1), "{}", text(&o));
    assert!(text(&o).contains(&format!("update available: {NEW}")), "{}", text(&o));
    assert!(f.unchanged());
    assert_eq!(f.dir_entries(), before);
}

#[test]
fn dry_run_downloads_nothing() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let base = serve(release_routes(&f, &tag, b"unused", None));
    let o = f.run(&base, &["--dry-run"]);
    assert_eq!(o.status.code(), Some(0), "{}", text(&o));
    assert!(text(&o).contains("dry run"), "{}", text(&o));
    assert!(f.unchanged());
    assert_eq!(f.dir_entries(), vec!["typr"]);
}

#[test]
fn tampered_checksum_keeps_the_binary() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let archive = f.archive(&[("typr", &fake_typr(NEW))]);
    let base = serve(release_routes(&f, &tag, &archive, Some("a".repeat(64))));
    let o = f.run(&base, &["--yes"]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("SHA-256 mismatch"), "{}", text(&o));
    assert!(f.unchanged());
    assert_eq!(f.dir_entries(), vec!["typr"]);
}

#[test]
fn archive_without_typr_is_refused() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let base = serve(release_routes(&f, &tag, &f.archive(&[("other", "x")]), None));
    let o = f.run(&base, &["--yes"]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("exactly `typr`"), "{}", text(&o));
    assert!(f.unchanged());
}

#[test]
fn a_binary_announcing_another_version_is_refused() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let base = serve(release_routes(
        &f,
        &tag,
        &f.archive(&[("typr", &fake_typr("1.2.3"))]),
        None,
    ));
    let o = f.run(&base, &["--yes"]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("announces 1.2.3"), "{}", text(&o));
    assert!(f.unchanged());
}

#[test]
fn unknown_tag_is_a_clean_404() {
    let f = Fixture::new(".local/bin/typr");
    let base = serve(Routes::new());
    let o = f.run(&base, &["--version", "0.0.42", "--yes"]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("no release is tagged v0.0.42"), "{}", text(&o));
}

#[test]
fn rate_limit_is_explained() {
    let f = Fixture::new(".local/bin/typr");
    let mut r = Routes::new();
    r.insert(
        "/repos/we-data-ch/typr/releases/latest".into(),
        (403, br#"{"message":"API rate limit exceeded for 1.2.3.4."}"#.to_vec()),
    );
    let o = f.run(&serve(r), &["--check"]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("rate limit"), "{}", text(&o));
}

#[test]
fn managed_install_is_refused_without_force() {
    let f = Fixture::new(".cargo/bin/typr");
    let base = serve(Routes::new()); // refused before any request
    let o = f.run(&base, &["--yes"]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("cargo install typr --force"), "{}", text(&o));
    assert!(f.unchanged());
}

#[test]
fn unwritable_folder_is_reported_before_downloading() {
    use std::os::unix::fs::PermissionsExt;
    let f = Fixture::new(".local/bin/typr");
    let dir = f.exe.parent().unwrap().to_path_buf();
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o555)).unwrap();
    let root_ignores_permissions = std::fs::File::create(dir.join("probe")).is_ok();
    if !root_ignores_permissions {
        let o = f.run(&serve(Routes::new()), &["--yes"]);
        assert_eq!(o.status.code(), Some(2), "{}", text(&o));
        assert!(text(&o).contains("cannot write to"), "{}", text(&o));
    }
    std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o755)).unwrap();
}

#[test]
fn without_a_terminal_it_asks_for_yes() {
    let f = Fixture::new(".local/bin/typr");
    let tag = format!("v{NEW}");
    let base = serve(release_routes(&f, &tag, b"unused", None));
    let o = f.run(&base, &[]);
    assert_eq!(o.status.code(), Some(2), "{}", text(&o));
    assert!(text(&o).contains("--yes"), "{}", text(&o));
    assert!(f.unchanged());
}
