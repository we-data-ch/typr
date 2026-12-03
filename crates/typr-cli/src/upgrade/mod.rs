//! `typr upgrade`: replace the running `typr` with a published release.
//!
//! Explicit only — `typr` never checks for updates on its own. The release's
//! `checksums.txt` is the source of truth for the SHA-256, as for
//! `install/install.sh`, Homebrew and Scoop; GitHub's per-asset `digest` is
//! checked as well when it exists. A binary another package manager owns, or a
//! `target/` build, is refused unless `--force`. Plan: `update.md`.
//!
//! Test hooks, on the model of `TYPR_INSTALL_ORIGIN`: `TYPR_UPGRADE_REPO`,
//! `TYPR_UPGRADE_API_BASE`, `TYPR_UPGRADE_DOWNLOAD_BASE`.

pub mod install;
pub mod release;

use crate::download::{self, confirm, digest_matches, sha256_file};
use release::Release;
use std::cmp::Ordering;
use std::path::{Path, PathBuf};

const CURL_HINT: &str =
    "install curl, or reinstall typr with the install script: https://github.com/we-data-ch/typr/tree/main/install";

/// Exit codes.
pub const UP_TO_DATE: i32 = 0;
pub const UPDATE_AVAILABLE: i32 = 1;
pub const FAILED: i32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Channel {
    Stable,
    Beta,
}

impl Channel {
    pub fn parse(s: &str) -> Result<Channel, String> {
        match s {
            "stable" => Ok(Channel::Stable),
            "beta" => Ok(Channel::Beta),
            _ => Err(format!("unknown channel '{s}' (stable or beta)")),
        }
    }

    fn name(self) -> &'static str {
        match self {
            Channel::Stable => "stable",
            Channel::Beta => "beta",
        }
    }
}

/// Flags of `typr upgrade`.
pub struct Options {
    pub check: bool,
    pub dry_run: bool,
    /// An exact tag (`v` optional): upgrade or downgrade to it.
    pub version: Option<String>,
    pub channel: Channel,
    pub yes: bool,
    pub force: bool,
}

/// Where releases are read from.
struct Source {
    repo: String,
    api_base: String,
    download_base: String,
}

impl Source {
    fn from_env() -> Source {
        let var = |k: &str| std::env::var(k).ok().filter(|v| !v.is_empty());
        let repo = var("TYPR_UPGRADE_REPO").unwrap_or_else(|| "we-data-ch/typr".to_string());
        let api_base = var("TYPR_UPGRADE_API_BASE").unwrap_or_else(|| "https://api.github.com".to_string());
        let download_base =
            var("TYPR_UPGRADE_DOWNLOAD_BASE").unwrap_or_else(|| format!("https://github.com/{repo}/releases/download"));
        Source {
            repo,
            api_base: api_base.trim_end_matches('/').to_string(),
            download_base: download_base.trim_end_matches('/').to_string(),
        }
    }

    fn api(&self, path: &str) -> String {
        format!("{}/repos/{}/{path}", self.api_base, self.repo)
    }

    fn download(&self, tag: &str, file: &str) -> String {
        format!("{}/{tag}/{file}", self.download_base)
    }

    /// GET a GitHub API endpoint; 404 and rate limits become clear messages.
    fn get_json(&self, path: &str, not_found: &str) -> Result<String, String> {
        let url = self.api(path);
        let (status, body) = download::get_with_status(
            &url,
            &[
                "Accept: application/vnd.github+json",
                "User-Agent: typr-upgrade",
                "X-GitHub-Api-Version: 2022-11-28",
            ],
            CURL_HINT,
        )?;
        match status {
            200 => Ok(body),
            404 => Err(not_found.to_string()),
            403 | 429 if body.to_ascii_lowercase().contains("rate limit") => Err(
                "GitHub's API rate limit is reached for your IP address (60 requests per hour without a token). \
                 Try again later; your network is fine."
                    .to_string(),
            ),
            _ => Err(format!("GitHub answered HTTP {status} for {url}")),
        }
    }

    fn resolve(&self, opts: &Options) -> Result<Release, String> {
        match (&opts.version, opts.channel) {
            (Some(v), _) => {
                let tag = release::normalize_tag(v);
                release::parse_release(&self.get_json(
                    &format!("releases/tags/{tag}"),
                    &format!(
                        "no release is tagged {tag} on https://github.com/{}/releases.",
                        self.repo
                    ),
                )?)
            }
            (None, Channel::Stable) => release::parse_release(&self.get_json(
                "releases/latest",
                &format!(
                    "no stable release is published on https://github.com/{}/releases.",
                    self.repo
                ),
            )?),
            (None, Channel::Beta) => release::pick_beta(&self.get_json(
                "releases?per_page=30",
                &format!("cannot list the releases of {}.", self.repo),
            )?),
        }
    }
}

/// Run `typr upgrade`; returns the exit code (0 up to date or upgraded,
/// 1 an update is available under `--check`, 2 failed).
pub fn upgrade(opts: &Options) -> i32 {
    match run(opts) {
        Ok(code) => code,
        Err(msg) => {
            eprintln!("error: {msg}");
            FAILED
        }
    }
}

fn canonical_env_dir(key: &str) -> Option<PathBuf> {
    std::env::var_os(key)
        .filter(|v| !v.is_empty())
        .map(PathBuf::from)
        .map(|p| p.canonicalize().unwrap_or(p))
}

fn run(opts: &Options) -> Result<i32, String> {
    let current = env!("CARGO_PKG_VERSION");
    let installing = !opts.check && !opts.dry_run;

    // Validate a pinned version before touching the network.
    if let Some(v) = &opts.version {
        release::parse_version(v)?;
    }

    // 1. Which binary, and who owns it. A symlink is followed: the file it
    //    points to is the one replaced.
    let exe = std::env::current_exe()
        .and_then(|p| p.canonicalize())
        .map_err(|e| format!("cannot locate the running typr: {e}"))?;
    let dir = exe
        .parent()
        .ok_or_else(|| format!("{} has no parent directory", exe.display()))?
        .to_path_buf();
    let home = canonical_env_dir(if cfg!(windows) { "USERPROFILE" } else { "HOME" });
    let install_dir = canonical_env_dir("TYPR_INSTALL_DIR");
    let kind = install::classify(
        &exe,
        Path::new("/.dockerenv").exists(),
        home.as_deref(),
        install_dir.as_deref(),
    );

    if installing {
        if kind.needs_force() {
            if !opts.force {
                return Err(format!(
                    "{}\n  Not replacing {}. Pass --force to replace it anyway.",
                    kind.advice(),
                    exe.display()
                ));
            }
            eprintln!(
                "warning: --force: {}\n  Replacing it anyway: the owner will not know about this version, may overwrite it on its next update, or report the install as broken.",
                kind.advice()
            );
        }
        install::check_writable(&dir)?;
        install::clean_leftovers(&dir);
    }

    // 2. What this platform downloads.
    let triple = release::current_triple().ok_or_else(|| {
        format!(
            "no TypR release is built for {}/{} ({}); build from source: cargo install typr",
            std::env::consts::OS,
            std::env::consts::ARCH,
            release::current_env()
        )
    })?;
    let os = std::env::consts::OS;

    // 3. Which release.
    let source = Source::from_env();
    let rel = source.resolve(opts)?;
    let tag = release::normalize_tag(&rel.tag_name);
    let target = tag.trim_start_matches('v').to_string();
    let asset = release::asset_name(&tag, &triple, os);
    let order = release::compare(current, &target)?;
    let label = if rel.prerelease { "beta" } else { opts.channel.name() };

    match order {
        Ordering::Equal => {
            println!("typr {current} ({label}) — up to date.");
            return Ok(UP_TO_DATE);
        }
        Ordering::Greater if opts.version.is_none() => {
            println!("typr {current} is newer than the latest {label} release ({target}); nothing to do.");
            println!("  To go back to it anyway: typr upgrade --version {tag}");
            return Ok(UP_TO_DATE);
        }
        _ => {}
    }
    let downgrade = order == Ordering::Greater;
    if rel.asset(&asset).is_none() && !rel.assets.is_empty() {
        return Err(format!("release {tag} has no asset {asset} for this platform."));
    }

    if opts.check {
        let what = if downgrade {
            "older version available"
        } else {
            "update available"
        };
        println!("typr {current} ({label}) — {what}: {target}");
        println!("  {asset}");
        if kind.needs_force() {
            println!("  note: {}", kind.advice());
        }
        return Ok(UPDATE_AVAILABLE);
    }

    println!(
        "TypR {tag} (current {current}){}",
        if downgrade { " — DOWNGRADE" } else { "" }
    );
    println!("  target   {triple}");
    println!("  asset    {asset}");
    println!("  folder   {}", dir.display());
    if opts.dry_run {
        if kind.needs_force() {
            println!("  note: {}", kind.advice());
        }
        println!("(dry run: nothing downloaded, nothing written)");
        return Ok(UP_TO_DATE);
    }

    let question = if downgrade {
        format!("Downgrade {} from {current} to the older {target}?", exe.display())
    } else {
        format!("Download and replace {}?", exe.display())
    };
    if !confirm(&question, opts.yes)? {
        return Err("declined; nothing was changed.".to_string());
    }

    // 4. Download, verify, unpack, try, replace.
    let tmp = install::TempDir::new_in(&dir)?;
    let checksums = tmp.path().join("checksums.txt");
    download::curl(
        &[
            "--output",
            &checksums.to_string_lossy(),
            &source.download(&tag, "checksums.txt"),
        ],
        CURL_HINT,
    )
    .map_err(|e| format!("checksums.txt of {tag}: {e}"))?;
    let expected = download::checksum_for(
        &std::fs::read_to_string(&checksums).map_err(|e| format!("cannot read checksums.txt: {e}"))?,
        &asset,
    )?;

    let archive = tmp.path().join(&asset);
    download::curl(
        &["--output", &archive.to_string_lossy(), &source.download(&tag, &asset)],
        CURL_HINT,
    )
    .map_err(|e| format!("{asset}: {e}"))?;
    let got = sha256_file(&archive).map_err(|e| e.to_string())?;
    if got != expected {
        return Err(format!(
            "SHA-256 mismatch for {asset} (checksums.txt says {expected}, the download is {got}); {} was not changed.",
            exe.display()
        ));
    }
    if let Some(digest) = rel.asset(&asset).and_then(|a| a.digest.as_deref()) {
        if !digest_matches(&got, digest) {
            return Err(format!(
                "GitHub's digest for {asset} ({digest}) disagrees with checksums.txt; {} was not changed.",
                exe.display()
            ));
        }
    }
    println!("→ SHA-256 verified");

    let unpacked = tmp.path().join("unpacked");
    std::fs::create_dir(&unpacked).map_err(|e| e.to_string())?;
    download::unpack(&archive, &unpacked)?;
    let new_binary = install::unpacked_binary(&unpacked, release::binary_name(os))?;
    install::make_executable(&new_binary)?;

    // A binary that does not start (wrong architecture, missing library) or
    // announces another version never replaces the working one.
    let out = std::process::Command::new(&new_binary)
        .arg("--version")
        .output()
        .map_err(|e| {
            format!(
                "the downloaded typr does not start ({e}); {} was not changed.",
                exe.display()
            )
        })?;
    let announced = release::version_from_output(&String::from_utf8_lossy(&out.stdout));
    let same = announced
        .as_deref()
        .map(|v| release::compare(v, &target) == Ok(Ordering::Equal))
        .unwrap_or(false);
    if !out.status.success() || !same {
        return Err(format!(
            "the downloaded typr announces {} instead of {target}; {} was not changed.",
            announced.as_deref().unwrap_or("nothing"),
            exe.display()
        ));
    }

    install::replace(&exe, &new_binary)?;
    println!("→ {} replaced ({current} → {target})", exe.display());
    Ok(UP_TO_DATE)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn channels_parse() {
        assert_eq!(Channel::parse("stable").unwrap(), Channel::Stable);
        assert_eq!(Channel::parse("beta").unwrap(), Channel::Beta);
        assert!(Channel::parse("nightly").is_err());
    }
}
