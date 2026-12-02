//! What to install: GitHub release JSON, semver comparison, target triple and
//! asset names. Everything here is pure and tested without a network.

use serde::Deserialize;
use std::cmp::Ordering;

/// One asset of a GitHub release.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
pub struct Asset {
    pub name: String,
    /// GitHub's `sha256:<hex>` digest, when it publishes one.
    #[serde(default)]
    pub digest: Option<String>,
}

/// The parts of a GitHub release `typr upgrade` reads.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
pub struct Release {
    pub tag_name: String,
    #[serde(default)]
    pub prerelease: bool,
    #[serde(default)]
    pub draft: bool,
    #[serde(default)]
    pub assets: Vec<Asset>,
}

impl Release {
    pub fn asset(&self, name: &str) -> Option<&Asset> {
        self.assets.iter().find(|a| a.name == name)
    }
}

/// The release object of `/releases/latest` or `/releases/tags/<tag>`.
pub fn parse_release(json: &str) -> Result<Release, String> {
    serde_json::from_str(json).map_err(|e| format!("unreadable release data from GitHub: {e}"))
}

/// The newest published prerelease out of the `/releases` list (GitHub sorts
/// it newest first). Drafts are skipped; they are not downloadable anyway.
pub fn pick_beta(json: &str) -> Result<Release, String> {
    let list: Vec<Release> =
        serde_json::from_str(json).map_err(|e| format!("unreadable release list from GitHub: {e}"))?;
    list.into_iter()
        .find(|r| r.prerelease && !r.draft)
        .ok_or_else(|| "no prerelease is published; use the stable channel, or pin one with --version.".to_string())
}

/// `0.6.3` and `v0.6.3` both name the tag `v0.6.3`.
pub fn normalize_tag(spec: &str) -> String {
    let spec = spec.trim();
    if spec.starts_with('v') {
        spec.to_string()
    } else {
        format!("v{spec}")
    }
}

/// The semver version of a tag or version string (`v` optional).
pub fn parse_version(tag: &str) -> Result<semver::Version, String> {
    let bare = tag.trim().trim_start_matches('v');
    semver::Version::parse(bare).map_err(|e| format!("'{tag}' is not a version (vX.Y.Z): {e}"))
}

/// Semver order of `current` against `candidate`, prereleases included.
pub fn compare(current: &str, candidate: &str) -> Result<Ordering, String> {
    Ok(parse_version(current)?.cmp(&parse_version(candidate)?))
}

/// Is `candidate` a newer version than `current`?
#[cfg(test)]
pub fn is_newer(current: &str, candidate: &str) -> Result<bool, String> {
    Ok(compare(current, candidate)? == Ordering::Less)
}

/// The Rust target triple `release.yml` builds for this OS/arch/libc, as
/// `std::env::consts` and `target_env` name them. `None` when no release
/// asset exists for it: there is no silent fallback.
pub fn target_triple(os: &str, arch: &str, env: &str) -> Option<String> {
    let arch = match arch {
        "x86_64" | "aarch64" => arch,
        _ => return None,
    };
    let rest = match (os, env) {
        ("linux", "musl") => "unknown-linux-musl",
        ("linux", "gnu") => "unknown-linux-gnu",
        ("macos", _) => "apple-darwin",
        ("windows", "msvc") => "pc-windows-msvc",
        _ => return None,
    };
    Some(format!("{arch}-{rest}"))
}

/// The libc/ABI this binary was compiled against.
pub fn current_env() -> &'static str {
    if cfg!(target_env = "musl") {
        "musl"
    } else if cfg!(target_env = "gnu") {
        "gnu"
    } else if cfg!(target_env = "msvc") {
        "msvc"
    } else {
        ""
    }
}

/// The triple of the running binary, if releases ship one.
pub fn current_triple() -> Option<String> {
    target_triple(std::env::consts::OS, std::env::consts::ARCH, current_env())
}

/// `typr-<tag>-<triple>.<ext>`, the tag keeping its `v` as `release.yml` publishes it.
pub fn asset_name(tag: &str, triple: &str, os: &str) -> String {
    let ext = if os == "windows" { "zip" } else { "tar.gz" };
    format!("typr-{tag}-{triple}.{ext}")
}

/// The binary inside the archive.
pub fn binary_name(os: &str) -> &'static str {
    if os == "windows" {
        "typr.exe"
    } else {
        "typr"
    }
}

/// The version a `typr --version` line announces (`typr-cli 0.6.2` → `0.6.2`).
pub fn version_from_output(output: &str) -> Option<String> {
    output.lines().next()?.split_whitespace().last().map(str::to_string)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn triples_follow_the_release_matrix() {
        for arch in ["x86_64", "aarch64"] {
            assert_eq!(
                target_triple("linux", arch, "musl").unwrap(),
                format!("{arch}-unknown-linux-musl")
            );
            assert_eq!(
                target_triple("linux", arch, "gnu").unwrap(),
                format!("{arch}-unknown-linux-gnu")
            );
            assert_eq!(
                target_triple("macos", arch, "").unwrap(),
                format!("{arch}-apple-darwin")
            );
            assert_eq!(
                target_triple("windows", arch, "msvc").unwrap(),
                format!("{arch}-pc-windows-msvc")
            );
        }
        assert_eq!(target_triple("linux", "riscv64", "gnu"), None);
        assert_eq!(target_triple("linux", "x86", "gnu"), None);
        assert_eq!(target_triple("freebsd", "x86_64", ""), None);
        assert_eq!(target_triple("windows", "x86_64", "gnu"), None);
        assert_eq!(target_triple("linux", "x86_64", ""), None);
    }

    #[test]
    fn asset_names_keep_the_v() {
        assert_eq!(
            asset_name("v0.6.3", "x86_64-unknown-linux-musl", "linux"),
            "typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz"
        );
        assert_eq!(
            asset_name("v0.6.3", "aarch64-pc-windows-msvc", "windows"),
            "typr-v0.6.3-aarch64-pc-windows-msvc.zip"
        );
        assert_eq!(binary_name("windows"), "typr.exe");
        assert_eq!(binary_name("macos"), "typr");
    }

    #[test]
    fn tags_are_normalized() {
        assert_eq!(normalize_tag("0.6.3"), "v0.6.3");
        assert_eq!(normalize_tag(" v0.6.3 "), "v0.6.3");
        assert!(parse_version("v0.6.3").is_ok());
        assert!(parse_version("latest").is_err());
    }

    #[test]
    fn versions_compare_by_semver() {
        assert!(is_newer("0.6.2", "0.6.3").unwrap());
        assert!(is_newer("0.6.2", "v0.7.0").unwrap());
        assert!(!is_newer("0.7.0", "0.6.10").unwrap());
        assert!(is_newer("0.6.3-beta.1", "0.6.3").unwrap());
        assert!(is_newer("0.6.3-beta.1", "0.6.3-beta.2").unwrap());
        assert!(!is_newer("0.6.3", "0.6.3").unwrap());
        assert_eq!(compare("0.6.3", "v0.6.3").unwrap(), Ordering::Equal);
        assert!(is_newer("0.6.3", "nope").is_err());
    }

    const LATEST: &str = r#"{"tag_name":"v0.6.3","prerelease":false,"assets":[
        {"name":"checksums.txt","digest":null},
        {"name":"typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz","digest":"sha256:ab"}]}"#;

    #[test]
    fn parses_a_release() {
        let r = parse_release(LATEST).unwrap();
        assert_eq!(r.tag_name, "v0.6.3");
        assert!(!r.prerelease);
        assert_eq!(
            r.asset("typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz")
                .unwrap()
                .digest
                .as_deref(),
            Some("sha256:ab")
        );
        assert!(r.asset("typr-v0.6.3-aarch64-apple-darwin.tar.gz").is_none());
        // no assets and no digest are both fine for the parser
        let bare = parse_release(r#"{"tag_name":"0.6.3"}"#).unwrap();
        assert_eq!(bare.tag_name, "0.6.3");
        assert!(bare.assets.is_empty());
        assert!(parse_release("not json").is_err());
    }

    #[test]
    fn picks_the_newest_published_prerelease() {
        let list = r#"[
            {"tag_name":"v0.7.0-beta.2","prerelease":true,"draft":true},
            {"tag_name":"v0.6.3","prerelease":false},
            {"tag_name":"v0.7.0-beta.1","prerelease":true},
            {"tag_name":"v0.6.3-beta.1","prerelease":true}]"#;
        assert_eq!(pick_beta(list).unwrap().tag_name, "v0.7.0-beta.1");
        assert!(pick_beta(r#"[{"tag_name":"v0.6.3"}]"#)
            .unwrap_err()
            .contains("no prerelease"));
        assert!(pick_beta("[]").is_err());
        assert!(pick_beta("{}").unwrap_err().contains("unreadable"));
    }

    #[test]
    fn reads_the_version_line() {
        assert_eq!(version_from_output("typr-cli 0.6.2\n").as_deref(), Some("0.6.2"));
        assert_eq!(
            version_from_output("typr 0.7.0-beta.1").as_deref(),
            Some("0.7.0-beta.1")
        );
        assert_eq!(version_from_output(""), None);
    }
}
