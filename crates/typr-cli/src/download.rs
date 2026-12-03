//! Fetching published artefacts, shared by `typr setup-r` and `typr upgrade`.
//!
//! Downloading and unpacking shell out to `curl` and `tar`, rather than
//! pulling in a full HTTP/TLS stack: TLS, proxies and certificates are then
//! whatever the machine's `curl` already uses. The pure parts (unpacker choice,
//! digest and `checksums.txt` parsing) are tested without a network.

use sha2::{Digest, Sha256};
use std::io::{BufRead, IsTerminal, Write};
use std::path::{Path, PathBuf};

/// Ask `question` on the terminal; `yes` answers it in advance. Without a
/// terminal and without `yes`, refuse rather than act unasked.
pub fn confirm(question: &str, yes: bool) -> Result<bool, String> {
    if yes {
        return Ok(true);
    }
    if !std::io::stdin().is_terminal() {
        return Err("refusing to install without asking: run in a terminal, or pass --yes.".to_string());
    }
    print!("{question} [y/N] ");
    std::io::stdout().flush().ok();
    let mut line = String::new();
    std::io::stdin()
        .lock()
        .read_line(&mut line)
        .map_err(|e| e.to_string())?;
    Ok(matches!(line.trim().to_ascii_lowercase().as_str(), "y" | "yes"))
}

/// Run `curl --fail --silent --show-error --location <args>`. `missing_hint`
/// is appended to the error when `curl` itself cannot be run.
pub fn curl(args: &[&str], missing_hint: &str) -> Result<std::process::Output, String> {
    std::process::Command::new("curl")
        .args(["--fail", "--silent", "--show-error", "--location"])
        .args(args)
        .output()
        .map_err(|e| format!("could not run curl ({e}); {missing_hint}"))
        .and_then(|o| {
            if o.status.success() {
                Ok(o)
            } else {
                Err(format!(
                    "download failed: {}",
                    String::from_utf8_lossy(&o.stderr).trim()
                ))
            }
        })
}

/// `GET url` with extra `headers`, returning the HTTP status and body instead
/// of failing on a 4xx/5xx, so callers can tell a 404 from a rate limit.
/// Only an unreachable server or a missing `curl` is an `Err`.
pub fn get_with_status(url: &str, headers: &[&str], missing_hint: &str) -> Result<(u16, String), String> {
    const MARK: &str = "\n__typr_http_status__:";
    let mut cmd = std::process::Command::new("curl");
    cmd.args(["--silent", "--show-error", "--location"]);
    for h in headers {
        cmd.args(["--header", h]);
    }
    let out = cmd
        .args(["--write-out", &format!("{MARK}%{{http_code}}"), url])
        .output()
        .map_err(|e| format!("could not run curl ({e}); {missing_hint}"))?;
    if !out.status.success() {
        return Err(format!(
            "cannot reach {url}: {}",
            String::from_utf8_lossy(&out.stderr).trim()
        ));
    }
    split_status(&String::from_utf8_lossy(&out.stdout), MARK).ok_or_else(|| format!("unexpected answer from {url}"))
}

fn split_status(stdout: &str, mark: &str) -> Option<(u16, String)> {
    let (body, code) = stdout.rsplit_once(mark)?;
    Some((code.trim().parse().ok()?, body.to_string()))
}

/// The `tar` to unpack `asset` with, and its flags. A `.zip` (Windows) goes to
/// the `tar.exe` Windows ships in `System32` (bsdtar, which reads zip): a
/// GNU tar earlier on the `PATH`, as Git Bash puts there, cannot.
pub fn unpacker(asset: &str, system_root: Option<PathBuf>) -> (PathBuf, &'static str) {
    if asset.ends_with(".zip") {
        let tar = system_root
            .map(|r| r.join("System32").join("tar.exe"))
            .unwrap_or_else(|| PathBuf::from("tar"));
        (tar, "-xf")
    } else {
        (PathBuf::from("tar"), "-xzf")
    }
}

/// Unpack `archive` into `dest` with [`unpacker`].
pub fn unpack(archive: &Path, dest: &Path) -> Result<(), String> {
    let name = archive
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_default();
    let (program, flags) = unpacker(&name, std::env::var_os("SystemRoot").map(PathBuf::from));
    let status = std::process::Command::new(&program)
        .arg(flags)
        .arg(archive)
        .arg("-C")
        .arg(dest)
        .status()
        .map_err(|e| format!("could not run {}: {e}", program.display()))?;
    status
        .success()
        .then_some(())
        .ok_or_else(|| format!("could not unpack {name}"))
}

/// Does the file's SHA-256 equal GitHub's `sha256:<hex>` digest?
pub fn digest_matches(file_hex: &str, digest: &str) -> bool {
    digest
        .strip_prefix("sha256:")
        .is_some_and(|d| d.eq_ignore_ascii_case(file_hex))
}

/// Lowercase hex SHA-256 of a file.
pub fn sha256_file(path: &Path) -> std::io::Result<String> {
    let mut hasher = Sha256::new();
    std::io::copy(&mut std::fs::File::open(path)?, &mut hasher)?;
    Ok(hasher.finalize().iter().map(|b| format!("{b:02x}")).collect())
}

/// Lowercase hex SHA-256 of an arbitrary byte slice.
pub fn sha256_bytes(bytes: &[u8]) -> String {
    let mut hasher = Sha256::new();
    hasher.update(bytes);
    hasher.finalize().iter().map(|b| format!("{b:02x}")).collect()
}

/// The lowercase SHA-256 that a `sha256sum`-style `checksums.txt` lists for
/// exactly `asset` (`<hash>  <name>` or `<hash> *<name>`). A missing line, a
/// duplicated one, or a hash that is not 64 hex digits is an error: no regex,
/// no prefix match, no guessing.
pub fn checksum_for(checksums: &str, asset: &str) -> Result<String, String> {
    let mut found: Option<String> = None;
    for line in checksums.lines() {
        let line = line.trim_end_matches('\r');
        let Some((hash, rest)) = line.split_once(char::is_whitespace) else {
            continue;
        };
        let name = rest.trim_start();
        let name = name.strip_prefix('*').unwrap_or(name);
        if name != asset {
            continue;
        }
        if hash.len() != 64 || !hash.bytes().all(|b| b.is_ascii_hexdigit()) {
            return Err(format!("malformed checksums.txt line for {asset}: {line}"));
        }
        if found.is_some() {
            return Err(format!("checksums.txt lists {asset} more than once"));
        }
        found = Some(hash.to_ascii_lowercase());
    }
    found.ok_or_else(|| format!("checksums.txt has no line for {asset}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn zip_archives_use_the_windows_tar() {
        let (tar, flags) = unpacker("rig-windows-x86_64-0.11.1.zip", Some(PathBuf::from(r"C:\Windows")));
        assert_eq!(tar, PathBuf::from(r"C:\Windows").join("System32").join("tar.exe"));
        assert_eq!(flags, "-xf");
        assert_eq!(unpacker("rig-windows-x86_64-0.11.1.zip", None).0, PathBuf::from("tar"));
        assert_eq!(
            unpacker("rig-linux-x86_64-0.11.1.tar.gz", Some(PathBuf::from(r"C:\Windows"))),
            (PathBuf::from("tar"), "-xzf")
        );
    }

    #[test]
    fn status_is_split_from_the_body() {
        assert_eq!(split_status("{}\nM:404", "\nM:"), Some((404, "{}".to_string())));
        assert_eq!(split_status("a\nM:b\nM:200", "\nM:"), Some((200, "a\nM:b".to_string())));
        assert_eq!(split_status("no mark", "\nM:"), None);
    }

    #[test]
    fn digest_comparison_ignores_case_and_requires_sha256() {
        assert!(digest_matches("abcd", "sha256:ABCD"));
        assert!(!digest_matches("abcd", "sha256:abce"));
        assert!(!digest_matches("abcd", "md5:abcd"));
        assert!(!digest_matches("abcd", "abcd"));
    }

    #[test]
    fn sha256_of_a_file() {
        let p = std::env::temp_dir().join(format!("typr-sha-{}", std::process::id()));
        std::fs::write(&p, "abc").unwrap();
        let got = sha256_file(&p).unwrap();
        let _ = std::fs::remove_file(&p);
        assert_eq!(got, "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
    }

    const H1: &str = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    const H2: &str = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";

    #[test]
    fn checksum_for_matches_the_exact_name() {
        let sums = format!(
            "{H1}  typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz\n{H2} *typr-v0.6.3-x86_64-pc-windows-msvc.zip\r\n"
        );
        assert_eq!(
            checksum_for(&sums, "typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz").unwrap(),
            H1
        );
        assert_eq!(
            checksum_for(&sums, "typr-v0.6.3-x86_64-pc-windows-msvc.zip").unwrap(),
            H2
        );
        // no prefix or suffix match
        assert!(checksum_for(&sums, "typr-v0.6.3-x86_64-unknown-linux-musl.tar")
            .unwrap_err()
            .contains("no line"));
        assert!(checksum_for(&sums, "musl.tar.gz").unwrap_err().contains("no line"));
    }

    #[test]
    fn checksum_for_rejects_malformed_and_duplicated_lines() {
        assert!(checksum_for("abcd  a.tar.gz\n", "a.tar.gz")
            .unwrap_err()
            .contains("malformed"));
        let not_hex = format!("{}  a.tar.gz\n", "z".repeat(64));
        assert!(checksum_for(&not_hex, "a.tar.gz").unwrap_err().contains("malformed"));
        let dup = format!("{H1}  a.tar.gz\n{H2}  a.tar.gz\n");
        assert!(checksum_for(&dup, "a.tar.gz").unwrap_err().contains("more than once"));
        assert_eq!(
            checksum_for(&format!("{}  a.tar.gz", H1.to_uppercase()), "a.tar.gz").unwrap(),
            H1
        );
    }
}
