//! Startup check for the R packages TypR needs (`devtools`, `roxygen2`, `testthat`).
//!
//! The `typr` commands that call into these packages (see
//! `cli::required_r_packages`) run [`warn_if_missing`] with the packages they
//! use, which prints a one-line hint pointing at `typr init` when one is
//! absent. Commands that never call them (`check`, `run`, a single-file
//! `build`…) skip it. Since it sits on the hot path of those commands, it must
//! never cost an R subprocess in the common case:
//!
//! - the check is a pure `stat` of `<lib>/<pkg>/DESCRIPTION` over a list of
//!   candidate library directories (project `.uvr/library`, `R_LIBS_USER`
//!   / `R_LIBS` / `R_LIBS_SITE`, plus the paths cached from a previous run);
//! - `Rscript -e '.libPaths()'` is spawned **only** when that stat scan comes
//!   up short *and* the cached library list is missing or older than
//!   [`CACHE_TTL_SECS`] — i.e. essentially once per machine, then again at
//!   most once a day while a package really is missing;
//! - the result is cached in `<cache_home>/typr/r_deps.json`, which is
//!   self-invalidating: an uninstalled package stops satisfying the stat, and
//!   a newly installed one starts satisfying it immediately (no TTL wait),
//!   because it lands in one of the very directories being scanned.
//!
//! Every read path is fail-open: an unreadable/unparsable/incompatible cache
//! just means "no cache", and an environment where R cannot be probed at all
//! stays silent rather than nagging with a guess.

use serde::Deserialize;
use serde::Serialize;
use std::fs;
use std::path::PathBuf;
use std::time::SystemTime;
use std::time::UNIX_EPOCH;

const YELLOW: &str = "\x1b[33m";
const GREEN: &str = "\x1b[32m";
const RED: &str = "\x1b[31m";
const BOLD: &str = "\x1b[1m";
const RESET: &str = "\x1b[0m";

/// R packages TypR's own toolchain calls into (`devtools::document` →
/// `roxygen2`, `devtools::test` → `testthat`).
pub const REQUIRED_PACKAGES: [&str; 3] = ["devtools", "roxygen2", "testthat"];

/// Bump when the cache layout changes.
pub const CACHE_FORMAT_VERSION: u32 = 1;

/// How long a probed `.libPaths()` list (or a "Rscript is not reachable"
/// verdict) is trusted before another subprocess is allowed.
pub const CACHE_TTL_SECS: u64 = 24 * 60 * 60;

/// Cached result of the last real probe. Only the *library paths* need the
/// TTL — package presence itself is re-derived by `stat` on every run.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct DepsCache {
    pub format: u32,
    pub typr_version: String,
    /// Unix timestamp of the last `Rscript` probe.
    pub probed_at: u64,
    /// `.libPaths()` as reported by R at that probe.
    pub lib_paths: Vec<String>,
    /// `false` when `Rscript` could not be executed at all.
    pub r_available: bool,
}

impl DepsCache {
    fn is_compatible(&self) -> bool {
        self.format == CACHE_FORMAT_VERSION && self.typr_version == env!("CARGO_PKG_VERSION")
    }

    fn is_fresh(&self, now: u64) -> bool {
        now.saturating_sub(self.probed_at) < CACHE_TTL_SECS
    }
}

/// What the check concluded, without any I/O of its own.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DepsStatus {
    /// Required packages not found in any candidate library directory.
    pub missing: Vec<String>,
    /// `false` when R itself could not be reached (nothing can be concluded
    /// about the packages, so callers stay quiet about them).
    pub r_available: bool,
}

fn now_secs() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

pub(crate) fn cache_home() -> Option<PathBuf> {
    for var in ["XDG_CACHE_HOME", "LOCALAPPDATA"] {
        if let Ok(dir) = std::env::var(var) {
            if !dir.is_empty() {
                return Some(PathBuf::from(dir));
            }
        }
    }
    for var in ["HOME", "USERPROFILE"] {
        if let Ok(dir) = std::env::var(var) {
            if !dir.is_empty() {
                return Some(PathBuf::from(dir).join(".cache"));
            }
        }
    }
    None
}

pub fn cache_path() -> Option<PathBuf> {
    cache_home().map(|dir| dir.join("typr").join("r_deps.json"))
}

fn read_cache() -> Option<DepsCache> {
    let path = cache_path()?;
    let content = fs::read_to_string(path).ok()?;
    let cache: DepsCache = serde_json::from_str(&content).ok()?;
    cache.is_compatible().then_some(cache)
}

fn write_cache(cache: &DepsCache) {
    let Some(path) = cache_path() else { return };
    if let Some(parent) = path.parent() {
        if fs::create_dir_all(parent).is_err() {
            return;
        }
    }
    if let Ok(content) = serde_json::to_string_pretty(cache) {
        let _ = fs::write(path, content);
    }
}

/// Drop the cache so the next check re-probes R from scratch. Called after
/// `typr init` installed something.
pub fn invalidate_cache() {
    if let Some(path) = cache_path() {
        let _ = fs::remove_file(path);
    }
}

/// Library directories to `stat`, cheapest/most specific first: the project's
/// own uvr library, then the R library env vars, then whatever R reported at
/// the last probe.
fn candidate_lib_dirs(cached: Option<&DepsCache>) -> Vec<PathBuf> {
    let mut dirs: Vec<PathBuf> = Vec::new();

    if let Ok(cwd) = std::env::current_dir() {
        dirs.extend(crate::toolchain::project_env(&cwd).lib_dirs());
    }

    for var in ["R_LIBS_USER", "R_LIBS", "R_LIBS_SITE"] {
        if let Ok(value) = std::env::var(var) {
            for entry in value.split([':', ';']) {
                let entry = entry.trim();
                // `%V`-style placeholders are only expanded by R itself.
                if !entry.is_empty() && !entry.contains('%') {
                    dirs.push(PathBuf::from(entry));
                }
            }
        }
    }

    if let Some(cache) = cached {
        dirs.extend(cache.lib_paths.iter().map(PathBuf::from));
    }

    dirs.sort();
    dirs.dedup();
    dirs
}

/// An installed R package is a directory holding a `DESCRIPTION` file — the
/// same thing `.libPaths()` lookups key on.
pub fn is_installed_in(lib_dirs: &[PathBuf], package: &str) -> bool {
    lib_dirs
        .iter()
        .any(|dir| dir.join(package).join("DESCRIPTION").is_file())
}

fn scan(lib_dirs: &[PathBuf], packages: &[&str]) -> Vec<String> {
    packages
        .iter()
        .filter(|pkg| !is_installed_in(lib_dirs, pkg))
        .map(|pkg| pkg.to_string())
        .collect()
}

/// Ask R for its real `.libPaths()`. The one expensive path, guarded by the
/// TTL above. `None` means R could not be reached.
fn probe_lib_paths() -> Option<Vec<String>> {
    let output = crate::toolchain::current_env()
        .rscript_eval("cat(.libPaths(), sep = '\\n')")
        .command()
        .output()
        .ok()?;
    if !output.status.success() {
        return None;
    }
    Some(
        String::from_utf8_lossy(&output.stdout)
            .lines()
            .map(|line| line.trim().to_string())
            .filter(|line| !line.is_empty())
            .collect(),
    )
}

/// Full check of every package in [`REQUIRED_PACKAGES`].
pub fn check() -> DepsStatus {
    check_packages(&REQUIRED_PACKAGES)
}

/// Check `packages` only: stat-only when possible, one `Rscript` probe at most.
pub fn check_packages(packages: &[&str]) -> DepsStatus {
    let cached = read_cache();
    let dirs = candidate_lib_dirs(cached.as_ref());
    let missing = scan(&dirs, packages);

    // Fast path: everything found by `stat`, no subprocess, no cache write.
    if missing.is_empty() {
        return DepsStatus {
            missing,
            r_available: true,
        };
    }

    // Something looks missing. Trust a fresh cache rather than re-probing on
    // every invocation; only a stale (or absent) one earns a subprocess.
    let now = now_secs();
    if let Some(cache) = cached.as_ref() {
        if cache.is_fresh(now) {
            return DepsStatus {
                missing,
                r_available: cache.r_available,
            };
        }
    }

    match probe_lib_paths() {
        Some(lib_paths) => {
            let mut dirs = candidate_lib_dirs(cached.as_ref());
            dirs.extend(lib_paths.iter().map(PathBuf::from));
            dirs.sort();
            dirs.dedup();
            let missing = scan(&dirs, packages);
            write_cache(&DepsCache {
                format: CACHE_FORMAT_VERSION,
                typr_version: env!("CARGO_PKG_VERSION").to_string(),
                probed_at: now,
                lib_paths,
                r_available: true,
            });
            DepsStatus {
                missing,
                r_available: true,
            }
        }
        None => {
            write_cache(&DepsCache {
                format: CACHE_FORMAT_VERSION,
                typr_version: env!("CARGO_PKG_VERSION").to_string(),
                probed_at: now,
                lib_paths: cached.map(|c| c.lib_paths).unwrap_or_default(),
                r_available: false,
            });
            DepsStatus {
                missing,
                r_available: false,
            }
        }
    }
}

/// Set to any non-empty value (other than `0`) to silence the startup hint.
/// The internal harnesses (`typr case`, `typr fuzz`) set it on the `typr`
/// subprocesses they capture, so the hint never lands in an `observed.txt` or
/// in an `@run` oracle's captured output.
pub const SKIP_ENV_VAR: &str = "TYPR_SKIP_R_DEPS_CHECK";

pub fn check_is_disabled() -> bool {
    matches!(std::env::var(SKIP_ENV_VAR), Ok(value) if !value.is_empty() && value != "0")
}

/// Startup hint about `packages`, the ones the running command calls into.
/// Prints to **stderr** so it never pollutes generated output, and stays
/// silent when everything is in place.
pub fn warn_if_missing(packages: &[&str]) {
    if packages.is_empty() || check_is_disabled() {
        return;
    }
    let status = check_packages(packages);
    if !status.r_available {
        eprintln!(
            "{YELLOW}warning{RESET}: R was not found on this machine (`Rscript` is not on PATH).\n         \
             Install R first, then run {BOLD}typr init{RESET} to add the R packages TypR needs."
        );
        return;
    }
    if status.missing.is_empty() {
        return;
    }
    eprintln!(
        "{YELLOW}warning{RESET}: missing R package(s): {BOLD}{}{RESET}\n         \
         Run {BOLD}typr init{RESET} to install them.",
        status.missing.join(", ")
    );
}

/// `typr init` — install the required R packages as uvr dev-dependencies,
/// then refresh the cache.
pub fn init() {
    let status = check();

    if !status.r_available {
        eprintln!("{RED}error{RESET}: `Rscript` is not on PATH — install R before running `typr init`.");
        std::process::exit(1);
    }

    // uvr is checked even when every R package is already present: it is the
    // tool that manages them, so a missing uvr is worth reporting right away.
    if let Err(msg) = crate::toolchain::require_uvr() {
        eprintln!("{RED}error{RESET}: {msg}");
        std::process::exit(1);
    }

    if status.missing.is_empty() {
        println!(
            "{GREEN}✓{RESET} All required R packages are already installed ({}).",
            REQUIRED_PACKAGES.join(", ")
        );
        return;
    }

    if let Err(msg) = crate::toolchain::require_r(None).and_then(|_| crate::toolchain::require_uvr()) {
        eprintln!("{RED}error{RESET}: {msg}");
        std::process::exit(1);
    }
    if crate::toolchain::current_env().root().is_none() {
        eprintln!(
            "{RED}error{RESET}: not in a uvr project (no `uvr.toml`). \
             Run `uvr init --here <name>` here, then `typr init` again."
        );
        std::process::exit(1);
    }

    println!("Installing missing R package(s) via uvr: {}", status.missing.join(", "));
    let add = crate::toolchain::add_packages(&status.missing, true);
    println!(
        "Executing: {} {}",
        add.program,
        add.args
            .iter()
            .map(|a| a.to_string_lossy())
            .collect::<Vec<_>>()
            .join(" ")
    );

    let sync = crate::toolchain::sync(false);
    let ok = [add, sync]
        .iter()
        .all(|cmd| matches!(cmd.command().status(), Ok(s) if s.success()));
    invalidate_cache();
    if !ok {
        eprintln!("{RED}error{RESET}: R package installation failed.");
        std::process::exit(1);
    }
    let after = check();
    if after.missing.is_empty() {
        println!("{GREEN}✓{RESET} R dependencies installed.");
    } else {
        eprintln!(
            "{RED}error{RESET}: still missing after installation: {}",
            after.missing.join(", ")
        );
        std::process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    fn tmp_dir(tag: &str) -> PathBuf {
        let nanos = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_nanos())
            .unwrap_or(0);
        let dir = std::env::temp_dir().join(format!("typr-rdeps-{}-{}-{}", tag, std::process::id(), nanos));
        fs::create_dir_all(&dir).unwrap();
        dir
    }

    fn fake_package(lib: &Path, name: &str) {
        let pkg = lib.join(name);
        fs::create_dir_all(&pkg).unwrap();
        fs::write(pkg.join("DESCRIPTION"), format!("Package: {}\n", name)).unwrap();
    }

    #[test]
    fn detects_an_installed_package_by_stat() {
        let lib = tmp_dir("installed");
        fake_package(&lib, "devtools");

        assert!(is_installed_in(std::slice::from_ref(&lib), "devtools"));
        assert!(!is_installed_in(std::slice::from_ref(&lib), "testthat"));

        fs::remove_dir_all(&lib).unwrap();
    }

    #[test]
    fn a_directory_without_description_is_not_a_package() {
        let lib = tmp_dir("no-description");
        fs::create_dir_all(lib.join("testthat")).unwrap();

        assert!(!is_installed_in(std::slice::from_ref(&lib), "testthat"));

        fs::remove_dir_all(&lib).unwrap();
    }

    #[test]
    fn scan_reports_only_the_absent_packages() {
        let lib = tmp_dir("scan");
        fake_package(&lib, "devtools");

        assert_eq!(
            scan(std::slice::from_ref(&lib), &REQUIRED_PACKAGES),
            vec!["roxygen2".to_string(), "testthat".to_string()]
        );

        fake_package(&lib, "roxygen2");
        assert_eq!(
            scan(std::slice::from_ref(&lib), &REQUIRED_PACKAGES),
            vec!["testthat".to_string()]
        );

        fake_package(&lib, "testthat");
        assert!(scan(std::slice::from_ref(&lib), &REQUIRED_PACKAGES).is_empty());

        fs::remove_dir_all(&lib).unwrap();
    }

    #[test]
    fn scan_checks_only_the_requested_packages() {
        let lib = tmp_dir("scan-subset");
        fake_package(&lib, "testthat");

        assert!(scan(std::slice::from_ref(&lib), &["testthat"]).is_empty());
        assert!(scan(std::slice::from_ref(&lib), &[]).is_empty());
        assert_eq!(
            scan(std::slice::from_ref(&lib), &["devtools"]),
            vec!["devtools".to_string()]
        );

        fs::remove_dir_all(&lib).unwrap();
    }

    #[test]
    fn candidate_dirs_start_with_the_uvr_library() {
        let project = tmp_dir("uvr");
        fs::write(project.join("uvr.toml"), "").unwrap();
        let lib = project.join(".uvr/library");
        fs::create_dir_all(&lib).unwrap();
        fake_package(&lib, "testthat");

        let dirs = crate::toolchain::project_env(&project).lib_dirs();
        assert_eq!(dirs, vec![project.canonicalize().unwrap().join(".uvr/library")]);
        assert!(is_installed_in(&dirs, "testthat"));

        fs::remove_dir_all(&project).unwrap();
    }

    #[test]
    fn a_cache_from_another_typr_version_is_ignored() {
        let stale = DepsCache {
            format: CACHE_FORMAT_VERSION,
            typr_version: "0.0.0-not-this-one".to_string(),
            probed_at: now_secs(),
            lib_paths: vec!["/nowhere".to_string()],
            r_available: true,
        };
        assert!(!stale.is_compatible());

        let wrong_format = DepsCache {
            format: CACHE_FORMAT_VERSION + 1,
            typr_version: env!("CARGO_PKG_VERSION").to_string(),
            ..stale.clone()
        };
        assert!(!wrong_format.is_compatible());
    }

    #[test]
    fn cache_freshness_follows_the_ttl() {
        let now = now_secs();
        let cache = DepsCache {
            format: CACHE_FORMAT_VERSION,
            typr_version: env!("CARGO_PKG_VERSION").to_string(),
            probed_at: now,
            lib_paths: vec![],
            r_available: true,
        };
        assert!(cache.is_fresh(now));
        assert!(cache.is_fresh(now + CACHE_TTL_SECS - 1));
        assert!(!cache.is_fresh(now + CACHE_TTL_SECS));
    }
}
