//! Where the running binary comes from, and replacing it in place.
//!
//! [`classify`] is pure. [`replace`] and the helpers around it touch only the
//! binary's own directory: a sibling temporary directory (same filesystem, so
//! `rename` is atomic) and, on Windows, a renamed backup of the old `.exe`.

use std::path::{Path, PathBuf};

/// Who owns the binary `typr upgrade` was asked to replace.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InstallKind {
    /// Under the user's home (the `install.sh` / `install.ps1` default) or `TYPR_INSTALL_DIR`.
    User,
    /// Another package manager tracks it; replacing it would desynchronize that manager.
    Managed {
        manager: &'static str,
        command: &'static str,
    },
    /// A `cargo build` output in a `target/` directory.
    DevBuild,
    /// Anywhere else (`/usr/bin`, `/usr/local/bin`, …): nobody can tell who put it there.
    Unknown,
}

impl InstallKind {
    /// Replacing it without `--force` is refused.
    pub fn needs_force(&self) -> bool {
        !matches!(self, InstallKind::User)
    }

    /// One line saying who owns the binary and how to update it instead.
    pub fn advice(&self) -> String {
        match self {
            InstallKind::User => String::new(),
            InstallKind::Managed { manager, command } => {
                format!("this typr is managed by {manager}; update it with: {command}")
            }
            InstallKind::DevBuild => {
                "this typr is a local build (target/); rebuild it with `cargo build --release` or `cargo install --path crates/typr-cli`"
                    .to_string()
            }
            InstallKind::Unknown => {
                "this typr is outside your home directory and was not installed by the TypR install script; \
                 update it the way it was installed, or reinstall with https://github.com/we-data-ch/typr/tree/main/install"
                    .to_string()
            }
        }
    }
}

/// `/` separators and lowercase, so one set of patterns serves Unix and Windows.
fn normalized(path: &Path) -> String {
    path.to_string_lossy().replace('\\', "/").to_ascii_lowercase()
}

/// Classify a canonical binary path. `home` and `install_dir` are canonical too
/// (`HOME`/`USERPROFILE` and `TYPR_INSTALL_DIR`); `docker` is "/.dockerenv exists".
pub fn classify(exe: &Path, docker: bool, home: Option<&Path>, install_dir: Option<&Path>) -> InstallKind {
    let p = normalized(exe);
    let has = |needle: &str| p.contains(needle);

    if docker {
        return InstallKind::Managed {
            manager: "Docker",
            command: "docker pull fabricehategekimana/typr:latest",
        };
    }
    if has("/.cargo/bin/") {
        return InstallKind::Managed {
            manager: "Cargo",
            command: "cargo install typr --force",
        };
    }
    if has("/cellar/typr/") || has("/homebrew/") || has("/linuxbrew/") {
        return InstallKind::Managed {
            manager: "Homebrew",
            command: "brew upgrade we-data-ch/typr/typr",
        };
    }
    if has("/scoop/apps/typr/") {
        return InstallKind::Managed {
            manager: "Scoop",
            command: "scoop update typr",
        };
    }
    if has("/mise/installs/typr/") {
        return InstallKind::Managed {
            manager: "mise",
            command: "mise upgrade typr",
        };
    }
    if has("/asdf/installs/typr/") || has("/.asdf/installs/typr/") {
        return InstallKind::Managed {
            manager: "asdf",
            command: "asdf install typr latest",
        };
    }
    if let Some(i) = p.find("/target/") {
        let rest = &p[i..];
        if rest.contains("/debug/") || rest.contains("/release/") {
            return InstallKind::DevBuild;
        }
    }
    let under =
        |dir: Option<&Path>| dir.is_some_and(|d| p.starts_with(&format!("{}/", normalized(d).trim_end_matches('/'))));
    if under(install_dir) || under(home) {
        return InstallKind::User;
    }
    InstallKind::Unknown
}

/// Can we create (and delete) a file in `dir`? Checked before downloading anything.
pub fn check_writable(dir: &Path) -> Result<(), String> {
    let probe = dir.join(format!(".typr-upgrade-probe-{}", std::process::id()));
    match std::fs::File::create(&probe) {
        Ok(_) => {
            let _ = std::fs::remove_file(&probe);
            Ok(())
        }
        Err(e) => Err(format!(
            "cannot write to {} ({e}).\n  typr upgrade never asks for administrator rights. Reinstall into a folder you own:\n    curl -fsSL https://raw.githubusercontent.com/we-data-ch/typr/main/install/install.sh | sh\n  (or set TYPR_INSTALL_DIR to choose the folder)",
            dir.display()
        )),
    }
}

const TEMP_PREFIX: &str = ".typr-upgrade-";

/// A temporary directory next to the binary, removed when dropped (success or error).
pub struct TempDir(PathBuf);

impl TempDir {
    pub fn new_in(dir: &Path) -> Result<TempDir, String> {
        let path = dir.join(format!("{TEMP_PREFIX}{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&path);
        std::fs::create_dir(&path).map_err(|e| format!("cannot create {}: {e}", path.display()))?;
        Ok(TempDir(path))
    }

    pub fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

/// Leftovers of an earlier `upgrade` in `dir`: temporary directories an
/// interrupted run (Ctrl-C) could not remove, and Windows `.old-<pid>.exe`
/// backups that were still running at the time. Errors are ignored: a backup
/// still in use stays until the next run.
pub fn clean_leftovers(dir: &Path) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    let own_temp = format!("{TEMP_PREFIX}{}", std::process::id());
    for entry in entries.flatten() {
        let name = entry.file_name().to_string_lossy().into_owned();
        if name.starts_with(TEMP_PREFIX) && name != own_temp && entry.path().is_dir() {
            let _ = std::fs::remove_dir_all(entry.path());
        } else if is_backup_name(&name) {
            let _ = std::fs::remove_file(entry.path());
        }
    }
}

/// `typr.old-<pid>.exe` next to `exe`: where Windows moves the running binary.
pub fn backup_path(exe: &Path, pid: u32) -> PathBuf {
    exe.with_file_name(format!("typr.old-{pid}.exe"))
}

fn is_backup_name(name: &str) -> bool {
    name.strip_prefix("typr.old-")
        .and_then(|r| r.strip_suffix(".exe"))
        .is_some_and(|pid| !pid.is_empty() && pid.bytes().all(|b| b.is_ascii_digit()))
}

/// The single file an unpacked release archive must contain.
pub fn unpacked_binary(dir: &Path, binary: &str) -> Result<PathBuf, String> {
    let names: Vec<String> = std::fs::read_dir(dir)
        .map_err(|e| e.to_string())?
        .flatten()
        .map(|e| e.file_name().to_string_lossy().into_owned())
        .collect();
    let path = dir.join(binary);
    if names.len() != 1 || names[0] != binary || !path.is_file() {
        return Err(format!(
            "the release archive should contain exactly `{binary}`, found: {}; not installing it.",
            if names.is_empty() {
                "nothing".to_string()
            } else {
                names.join(", ")
            }
        ));
    }
    Ok(path)
}

/// Make `path` executable (`0755`) on Unix.
pub fn make_executable(path: &Path) -> Result<(), String> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755))
            .map_err(|e| format!("cannot make {} executable: {e}", path.display()))?;
    }
    let _ = path;
    Ok(())
}

/// Put `new_binary` in place of `exe`. Both are in the same directory.
///
/// Unix: one `rename`, atomic even while `exe` runs, then `fsync` of the file
/// and its directory. Windows cannot overwrite a running `.exe` but can rename
/// it: `exe` moves to [`backup_path`], `new_binary` takes its name, and the
/// backup is restored if that second step fails.
pub fn replace(exe: &Path, new_binary: &Path) -> Result<(), String> {
    if cfg!(windows) {
        replace_by_backup(exe, new_binary, &backup_path(exe, std::process::id()))
    } else {
        replace_by_rename(exe, new_binary)
    }
}

fn replace_by_rename(exe: &Path, new_binary: &Path) -> Result<(), String> {
    if let Ok(f) = std::fs::File::open(new_binary) {
        let _ = f.sync_all();
    }
    std::fs::rename(new_binary, exe).map_err(|e| format!("cannot replace {}: {e}", exe.display()))?;
    if let Some(dir) = exe.parent() {
        // Directory fsync is a Unix notion; Windows refuses to open a directory as a file.
        if let Ok(d) = std::fs::File::open(dir) {
            let _ = d.sync_all();
        }
    }
    Ok(())
}

/// The Windows sequence, kept platform-neutral so it is tested everywhere.
pub fn replace_by_backup(exe: &Path, new_binary: &Path, backup: &Path) -> Result<(), String> {
    let _ = std::fs::remove_file(backup);
    std::fs::rename(exe, backup).map_err(|e| {
        format!(
            "cannot move {} aside ({e}); an antivirus or another typr process may be holding it. Nothing was changed.",
            exe.display()
        )
    })?;
    if let Err(e) = std::fs::rename(new_binary, exe) {
        return Err(match std::fs::rename(backup, exe) {
            Ok(()) => format!("cannot put the new typr in place ({e}); the old one was restored."),
            Err(e2) => format!(
                "cannot put the new typr in place ({e}) nor restore the old one ({e2}).\n  The old binary is at {}: rename it to {} to recover.",
                backup.display(),
                exe.display()
            ),
        });
    }
    // The running old binary cannot be deleted on Windows; the next upgrade's
    // `clean_leftovers` removes it. Elsewhere (tests) it goes now.
    let _ = std::fs::remove_file(backup);
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn kind(path: &str) -> InstallKind {
        classify(Path::new(path), false, Some(Path::new("/home/ana")), None)
    }

    fn manager(path: &str) -> &'static str {
        match kind(path) {
            InstallKind::Managed { manager, .. } => manager,
            other => panic!("{path}: expected a managed install, got {other:?}"),
        }
    }

    #[test]
    fn classifies_package_managers() {
        assert_eq!(manager("/home/ana/.cargo/bin/typr"), "Cargo");
        assert_eq!(manager("/opt/homebrew/Cellar/typr/0.6.2/bin/typr"), "Homebrew");
        assert_eq!(manager("/usr/local/Cellar/typr/0.6.2/bin/typr"), "Homebrew");
        assert_eq!(
            manager("/home/linuxbrew/.linuxbrew/Cellar/typr/0.6.2/bin/typr"),
            "Homebrew"
        );
        assert_eq!(manager(r"C:\Users\ana\scoop\apps\typr\current\typr.exe"), "Scoop");
        assert_eq!(
            manager("/home/ana/.local/share/mise/installs/typr/0.6.2/bin/typr"),
            "mise"
        );
        assert_eq!(manager("/home/ana/.asdf/installs/typr/0.6.2/bin/typr"), "asdf");
        assert!(matches!(
            classify(
                Path::new("/home/ana/.local/bin/typr"),
                true,
                Some(Path::new("/home/ana")),
                None
            ),
            InstallKind::Managed { manager: "Docker", .. }
        ));
    }

    #[test]
    fn classifies_dev_builds_user_installs_and_the_rest() {
        assert_eq!(kind("/home/ana/src/typr/target/release/typr"), InstallKind::DevBuild);
        assert_eq!(kind("/home/ana/src/typr/target/debug/typr"), InstallKind::DevBuild);
        assert_eq!(
            kind("/home/ana/src/typr/target/x86_64-unknown-linux-musl/release/typr"),
            InstallKind::DevBuild
        );
        assert_eq!(kind("/home/ana/.local/bin/typr"), InstallKind::User);
        assert_eq!(kind("/home/ana/bin/typr"), InstallKind::User);
        assert_eq!(kind("/home/anabel/.local/bin/typr"), InstallKind::Unknown);
        assert_eq!(kind("/usr/local/bin/typr"), InstallKind::Unknown);
        assert_eq!(kind("/usr/bin/typr"), InstallKind::Unknown);
        assert_eq!(
            classify(
                Path::new("/opt/tools/typr"),
                false,
                Some(Path::new("/home/ana")),
                Some(Path::new("/opt/tools"))
            ),
            InstallKind::User
        );
        assert_eq!(
            classify(
                Path::new(r"C:\Users\Ana\AppData\Local\Programs\typr\typr.exe"),
                false,
                Some(Path::new(r"C:\Users\ana")),
                None
            ),
            InstallKind::User
        );
        assert!(!InstallKind::User.needs_force());
        assert!(InstallKind::Unknown.needs_force());
        assert!(InstallKind::DevBuild.needs_force());
    }

    #[cfg(unix)]
    #[test]
    fn a_symlink_is_classified_by_its_target() {
        let dir = scratch("symlink");
        let real = dir.join("home/.cargo/bin");
        std::fs::create_dir_all(&real).unwrap();
        std::fs::write(real.join("typr"), "x").unwrap();
        std::fs::create_dir_all(dir.join("home/.local/bin")).unwrap();
        let link = dir.join("home/.local/bin/typr");
        std::os::unix::fs::symlink(real.join("typr"), &link).unwrap();
        let home = dir.join("home").canonicalize().unwrap();
        let exe = link.canonicalize().unwrap();
        assert!(matches!(
            classify(&exe, false, Some(&home), None),
            InstallKind::Managed { manager: "Cargo", .. }
        ));
        let _ = std::fs::remove_dir_all(&dir);
    }

    fn scratch(name: &str) -> PathBuf {
        let d = std::env::temp_dir().join(format!("typr-upgrade-test-{name}-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&d);
        std::fs::create_dir_all(&d).unwrap();
        d
    }

    #[test]
    fn backup_names_and_cleanup() {
        let exe = Path::new("/x/typr.exe");
        assert_eq!(backup_path(exe, 42), Path::new("/x/typr.old-42.exe"));
        assert!(is_backup_name("typr.old-42.exe"));
        assert!(!is_backup_name("typr.old-.exe"));
        assert!(!is_backup_name("typr.old-4x.exe"));
        assert!(!is_backup_name("typr.exe"));

        let dir = scratch("clean");
        std::fs::write(dir.join("typr.old-1.exe"), "").unwrap();
        std::fs::write(dir.join("typr.exe"), "").unwrap();
        std::fs::create_dir(dir.join(".typr-upgrade-1")).unwrap();
        clean_leftovers(&dir);
        assert!(!dir.join("typr.old-1.exe").exists());
        assert!(!dir.join(".typr-upgrade-1").exists());
        assert!(dir.join("typr.exe").exists());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn temp_dir_is_removed_on_drop() {
        let dir = scratch("tempdir");
        let path = {
            let t = TempDir::new_in(&dir).unwrap();
            std::fs::write(t.path().join("f"), "x").unwrap();
            t.path().to_path_buf()
        };
        assert!(!path.exists());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn archive_must_hold_exactly_the_binary() {
        let dir = scratch("unpacked");
        assert!(unpacked_binary(&dir, "typr").unwrap_err().contains("nothing"));
        std::fs::write(dir.join("typr"), "x").unwrap();
        assert_eq!(unpacked_binary(&dir, "typr").unwrap(), dir.join("typr"));
        std::fs::write(dir.join("README"), "x").unwrap();
        assert!(unpacked_binary(&dir, "typr").unwrap_err().contains("README"));
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn rename_replaces_the_binary() {
        let dir = scratch("rename");
        let exe = dir.join("typr");
        std::fs::write(&exe, "old").unwrap();
        std::fs::write(dir.join("new"), "new").unwrap();
        replace_by_rename(&exe, &dir.join("new")).unwrap();
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "new");
        assert!(!dir.join("new").exists());
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn backup_sequence_replaces_or_restores() {
        let dir = scratch("backup");
        let exe = dir.join("typr.exe");
        let backup = backup_path(&exe, 7);
        std::fs::write(&exe, "old").unwrap();
        std::fs::write(dir.join("new.exe"), "new").unwrap();
        replace_by_backup(&exe, &dir.join("new.exe"), &backup).unwrap();
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "new");
        assert!(!backup.exists());

        // the new binary is missing: the old one comes back
        let err = replace_by_backup(&exe, &dir.join("missing.exe"), &backup).unwrap_err();
        assert!(err.contains("restored"), "{err}");
        assert_eq!(std::fs::read_to_string(&exe).unwrap(), "new");
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[cfg(unix)]
    #[test]
    fn unwritable_directory_is_reported() {
        use std::os::unix::fs::PermissionsExt;
        let dir = scratch("ro");
        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o555)).unwrap();
        // root ignores permissions; the check is meaningless there
        let probe = std::fs::File::create(dir.join("p")).is_ok();
        if !probe {
            assert!(check_writable(&dir).unwrap_err().contains("TYPR_INSTALL_DIR"));
        }
        std::fs::set_permissions(&dir, std::fs::Permissions::from_mode(0o755)).unwrap();
        let _ = std::fs::remove_dir_all(&dir);
    }
}
