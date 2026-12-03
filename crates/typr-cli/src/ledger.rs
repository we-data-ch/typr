//! The project ledger (`typr ledger …`, rfcs/0037-project-ledger.md).
//!
//! Four directories, three roles: `spec/` is the state, `rfcs/` and `decisions/` are the journal
//! of changes, `cases/` holds observations. This module ties them together:
//!
//! ```text
//! spec/
//!   *.spec.ty                 contract files
//!   witnesses/<id>/<slug>.ty  one program per commitment, verdict in a `#@` header
//! spec.lock                   written by `typr ledger lock` only
//! ```
//!
//! * `init`     creates what is missing, changes nothing else;
//! * `status`   RFCs in flight, prose ratio, open cases;
//! * `verdicts` replays the witnesses (`PASS`, `PENDING`, `READY`, `FAIL`, `MALFORMED`);
//! * `lock`     rewrites `spec.lock`: a human, after gate 1;
//! * `check`    the link checker for CI (gate 2): `L001`…`L009`.
//!
//! Witnesses are judged by `typr_mcp::ledger`, the same code as the MCP `witness` tool.
//! Conformance of `TypR/` to the contract files (rfcs/0037 §"Contract files and conformance") is
//! not enforced by the compiler yet: `check` covers the lock, the decisions and the witnesses.

use serde::Serialize;
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};
use std::process::Command;
use typr_mcp::ledger::{self as witness_lib, Expect, RunOutput, Verdict, Witness};

const SPEC_DIR: &str = "spec";
const WITNESS_DIR: &str = "spec/witnesses";
const LOCK_FILE: &str = "spec.lock";
const LOCK_VERSION: i64 = 1;
const DEFAULT_WIP: usize = 2;
/// Above this many untagged cases, `check` summarizes them in one warning.
const UNTAGGED_LISTED: usize = 3;

const GREEN: &str = "\x1b[32m";
const CYAN: &str = "\x1b[36m";
const RED: &str = "\x1b[31m";
const YELLOW: &str = "\x1b[33m";
const GREY: &str = "\x1b[90m";
const BOLD: &str = "\x1b[1m";
const RESET: &str = "\x1b[0m";

/// Vendored copies of the process documents `init` hands to a project that lacks them
/// (`tests::vendored_templates_match_the_repository` catches drift).
const RFC_TEMPLATE: &str = include_str!("../configs/ledger/rfc-template.md");
const RFCS_README: &str = include_str!("../configs/ledger/rfcs-README.md");
const DECISIONS_README: &str = include_str!("../configs/ledger/decisions-README.md");
const CASES_README: &str = include_str!("../configs/ledger/cases-README.md");

fn die(message: &str) -> ! {
    eprintln!("{RED}error:{RESET} {message}");
    std::process::exit(1);
}

/// Every ledger command works from the repository root, where `decisions/` and `cases/` live.
fn enter_root() -> PathBuf {
    let root = crate::decisions::repo_root();
    if std::env::set_current_dir(&root).is_err() {
        die(&format!("cannot enter {}", root.display()));
    }
    root
}

// ── typr.toml [ledger] ─────────────────────────────────────────────────────────

#[derive(Debug, Default, PartialEq, Eq)]
struct LedgerConfig {
    /// `since`: L003 is an error only for decisions dated on or after this day.
    since: Option<String>,
    /// `wip`: the limit of RFCs in flight.
    wip: Option<usize>,
}

fn read_config(root: &Path) -> LedgerConfig {
    let table: toml::Table = std::fs::read_to_string(root.join("typr.toml"))
        .ok()
        .and_then(|s| toml::from_str(&s).ok())
        .unwrap_or_default();
    let ledger = table.get("ledger").and_then(|v| v.as_table());
    LedgerConfig {
        since: ledger
            .and_then(|l| l.get("since"))
            .and_then(|v| v.as_str())
            .map(String::from),
        wip: ledger
            .and_then(|l| l.get("wip"))
            .and_then(|v| v.as_integer())
            .map(|n| n.max(0) as usize),
    }
}

// ── Files under spec/ ──────────────────────────────────────────────────────────

/// Relative paths (with `/`) of every file under `dir`, sorted.
pub(crate) fn files_under(root: &Path, dir: &str) -> Vec<String> {
    fn walk(base: &Path, dir: &Path, out: &mut Vec<String>) {
        let Ok(rd) = std::fs::read_dir(dir) else { return };
        for entry in rd.filter_map(|e| e.ok()) {
            let path = entry.path();
            if path.is_dir() {
                walk(base, &path, out);
            } else if let Ok(rel) = path.strip_prefix(base) {
                out.push(rel.to_string_lossy().replace('\\', "/"));
            }
        }
    }
    let mut out = vec![];
    walk(root, &root.join(dir), &mut out);
    out.sort();
    out
}

/// `sha256:<hex>` over the sorted paths and contents of `spec/`, and the number of files.
fn spec_digest(root: &Path) -> (String, usize) {
    let files = files_under(root, SPEC_DIR);
    let mut hasher = Sha256::new();
    for rel in &files {
        hasher.update(rel.as_bytes());
        hasher.update([0]);
        hasher.update(std::fs::read(root.join(rel)).unwrap_or_default());
        hasher.update([0]);
    }
    let hex: String = hasher.finalize().iter().map(|b| format!("{b:02x}")).collect();
    (format!("sha256:{hex}"), files.len())
}

/// The contract files, in order: each is in scope for every witness, the way `std` is.
fn contracts(root: &Path) -> Vec<String> {
    files_under(root, SPEC_DIR)
        .into_iter()
        .filter(|f| f.ends_with(".spec.ty"))
        .filter_map(|f| std::fs::read_to_string(root.join(f)).ok())
        .collect()
}

// ── Witnesses ──────────────────────────────────────────────────────────────────

struct WitnessFile {
    /// `0037/slug`
    name: String,
    /// The folder under `spec/witnesses/`: a decision id or an RFC id.
    folder: String,
    path: String,
    source: String,
    parsed: Witness,
}

fn load_witnesses(root: &Path, only: Option<&str>) -> Vec<WitnessFile> {
    let prefix = format!("{WITNESS_DIR}/");
    files_under(root, WITNESS_DIR)
        .into_iter()
        .filter(|f| f.ends_with(".ty"))
        .filter_map(|path| {
            let rest = path.strip_prefix(&prefix)?.to_string();
            let (folder, file) = rest.split_once('/')?;
            if only.is_some_and(|id| !same_id(folder, id)) {
                return None;
            }
            let source = std::fs::read_to_string(root.join(&path)).ok()?;
            let mut parsed = witness_lib::parse(&source);
            match &parsed.id {
                Some(id) if id != folder => parsed
                    .problems
                    .push(format!("`#@witness {id}` does not match its folder `{folder}`")),
                _ => {}
            }
            Some(WitnessFile {
                name: format!("{folder}/{}", file.trim_end_matches(".ty")),
                folder: folder.to_string(),
                path,
                source,
                parsed,
            })
        })
        .collect()
}

/// `37`, `0037` and `0037-slug` all name decision 0037; RFC ids compare as written.
fn same_id(folder: &str, wanted: &str) -> bool {
    if folder.eq_ignore_ascii_case(wanted) {
        return true;
    }
    let number = |s: &str| s.split('-').next().and_then(|n| n.parse::<u32>().ok());
    !folder.to_uppercase().starts_with("RFC") && number(folder).is_some() && number(folder) == number(wanted)
}

#[derive(Debug, Serialize)]
struct Outcome {
    witness: String,
    path: String,
    declared: String,
    verdict: &'static str,
    reasons: Vec<String>,
    #[serde(skip)]
    fails_ci: bool,
}

/// Replays one witness with this compiler (and R, for `runs`).
fn evaluate(root: &Path, w: &WitnessFile, contracts: &[String]) -> Outcome {
    let mk = |verdict: Verdict, reasons: Vec<String>| Outcome {
        witness: w.name.clone(),
        path: w.path.clone(),
        declared: w.parsed.declared(),
        verdict: verdict.as_str(),
        reasons,
        fails_ci: verdict.fails_ci(),
    };
    if w.parsed.is_malformed() {
        return mk(Verdict::Malformed, w.parsed.problems.clone());
    }
    let transpile = !(w.parsed.emits.is_empty() && w.parsed.emits_not.is_empty());
    let observed = witness_lib::observe(&w.source, contracts, transpile);
    let run = if w.parsed.expect == Some(Expect::Runs) && observed.ok {
        Some(run_with_r(root, &w.source, contracts))
    } else {
        None
    };
    let (holds, reasons) = witness_lib::judge(
        &w.parsed,
        &observed,
        run.as_ref()
            .map(|(success, stdout)| RunOutput {
                success: *success,
                stdout,
            })
            .as_ref(),
    );
    mk(Verdict::of(&w.parsed, holds), reasons)
}

/// Builds and runs the witness as a throw-away project, through `typr run` (the `cases/`
/// sandbox recipe). Returns whether it succeeded, and its stdout.
fn run_with_r(_root: &Path, source: &str, contracts: &[String]) -> (bool, String) {
    let tmp = crate::cases::unique_tmp();
    let work = tmp.join("work");
    let setup = std::fs::create_dir_all(work.join("TypR"))
        .and_then(|_| std::fs::create_dir_all(work.join("R")))
        .and_then(|_| std::fs::write(work.join("DESCRIPTION"), crate::cases::MINIMAL_DESCRIPTION))
        .and_then(|_| std::fs::write(work.join("NAMESPACE"), crate::cases::MINIMAL_NAMESPACE))
        .and_then(|_| {
            let mut program = contracts.join("\n");
            program.push('\n');
            program.push_str(source);
            std::fs::write(work.join("TypR/main.ty"), program)
        });
    if setup.is_err() {
        return (false, String::new());
    }
    let result = std::env::current_exe().ok().and_then(|exe| {
        Command::new(exe)
            .arg("run")
            .current_dir(&work)
            .env(crate::r_deps::SKIP_ENV_VAR, "1")
            .output()
            .ok()
    });
    let _ = std::fs::remove_dir_all(&tmp);
    match result {
        Some(out) => (out.status.success(), String::from_utf8_lossy(&out.stdout).into_owned()),
        None => (false, String::new()),
    }
}

/// With another `typr` binary only the exit code of `typr check` is comparable: older releases
/// do not print diagnostic codes. So the verdict is `compiles` against `rejects`, nothing finer.
fn evaluate_with_compiler(compiler: &Path, w: &WitnessFile, contracts: &[String]) -> Option<bool> {
    let expect = w.parsed.expect.clone()?;
    if w.parsed.is_malformed() || expect == Expect::Runs {
        return None;
    }
    let tmp = crate::cases::unique_tmp();
    let work = tmp.join("work");
    let mut program = contracts.join("\n");
    program.push('\n');
    program.push_str(&w.source);
    let setup = std::fs::create_dir_all(work.join("TypR"))
        .and_then(|_| std::fs::create_dir_all(work.join("R")))
        .and_then(|_| std::fs::write(work.join("DESCRIPTION"), crate::cases::MINIMAL_DESCRIPTION))
        .and_then(|_| std::fs::write(work.join("NAMESPACE"), crate::cases::MINIMAL_NAMESPACE))
        .and_then(|_| std::fs::write(work.join("TypR/main.ty"), program));
    if setup.is_err() {
        return None;
    }
    let ok = Command::new(compiler)
        .arg("check")
        .current_dir(&work)
        .env(crate::r_deps::SKIP_ENV_VAR, "1")
        .output()
        .map(|o| o.status.success())
        .ok();
    let _ = std::fs::remove_dir_all(&tmp);
    ok.map(|compiled| match expect {
        Expect::Compiles => compiled,
        _ => !compiled,
    })
}

fn verdict_color(verdict: &str) -> &'static str {
    match verdict {
        "PASS" => GREEN,
        "READY" => CYAN,
        "PENDING" => GREY,
        _ => RED,
    }
}

fn print_outcome(o: &Outcome) {
    println!(
        "{}[{}]{RESET}  {}  {GREY}{}{RESET}",
        verdict_color(o.verdict),
        o.verdict,
        o.witness,
        o.declared
    );
    for r in &o.reasons {
        println!("        ✗ {r}");
    }
}

fn summarize(outcomes: &[Outcome]) -> String {
    let mut counts: std::collections::BTreeMap<&str, usize> = std::collections::BTreeMap::new();
    for o in outcomes {
        *counts.entry(o.verdict).or_insert(0) += 1;
    }
    counts
        .iter()
        .map(|(k, v)| format!("{k}={v}"))
        .collect::<Vec<_>>()
        .join("  ")
}

// ── typr ledger verdicts ───────────────────────────────────────────────────────

pub fn verdicts(id: Option<String>, against: Option<String>, compiler: Option<PathBuf>, json: bool) {
    let root = enter_root();
    if let Some(rev) = against {
        return expect_changes(&root, &rev, json);
    }
    let witnesses = load_witnesses(&root, id.as_deref());
    let contracts = contracts(&root);
    if witnesses.is_empty() {
        println!("No witness{}.", id.map(|i| format!(" for {i}")).unwrap_or_default());
        return;
    }
    if let Some(compiler) = compiler {
        return compare_compilers(&root, &witnesses, &contracts, &compiler, json);
    }
    let outcomes: Vec<Outcome> = witnesses.iter().map(|w| evaluate(&root, w, &contracts)).collect();
    if json {
        println!("{}", serde_json::to_string_pretty(&outcomes).unwrap_or_default());
    } else {
        outcomes.iter().for_each(print_outcome);
        println!("\nSummary: {}", summarize(&outcomes));
    }
    if outcomes.iter().any(|o| o.fails_ci) {
        std::process::exit(1);
    }
}

fn compare_compilers(root: &Path, witnesses: &[WitnessFile], contracts: &[String], other: &Path, json: bool) {
    #[derive(Serialize)]
    struct Diff {
        witness: String,
        declared: String,
        this_compiler: &'static str,
        other_compiler: &'static str,
    }
    let mut diffs = vec![];
    for w in witnesses {
        let ours = evaluate(root, w, contracts);
        let Some(holds) = evaluate_with_compiler(other, w, contracts) else {
            continue;
        };
        let theirs = Verdict::of(&w.parsed, holds).as_str();
        if theirs != ours.verdict {
            diffs.push(Diff {
                witness: w.name.clone(),
                declared: ours.declared,
                this_compiler: ours.verdict,
                other_compiler: theirs,
            });
        }
    }
    if json {
        println!("{}", serde_json::to_string_pretty(&diffs).unwrap_or_default());
        return;
    }
    println!("{GREY}(the other compiler is judged on compiles/rejects only: older releases do not print codes){RESET}");
    if diffs.is_empty() {
        println!("Same verdicts with {}.", other.display());
        return;
    }
    println!("{BOLD}{:<45} {:<24} {:<10} other{RESET}", "witness", "declared", "this");
    for d in &diffs {
        println!(
            "{:<45} {:<24} {:<10} {}",
            d.witness, d.declared, d.this_compiler, d.other_compiler
        );
    }
}

/// The `#@expect` lines that changed since `rev`: the gate-1 "verdict changes" table.
fn expect_changes(root: &Path, rev: &str, json: bool) {
    let git = |args: &[&str]| -> Option<String> {
        let out = Command::new("git").args(args).current_dir(root).output().ok()?;
        out.status
            .success()
            .then(|| String::from_utf8_lossy(&out.stdout).into_owned())
    };
    if git(&["rev-parse", "--verify", &format!("{rev}^{{commit}}")]).is_none() {
        die(&format!("`{rev}` is not a revision of this repository"));
    }
    let mut paths: std::collections::BTreeSet<String> = git(&["ls-tree", "-r", "--name-only", rev, "--", WITNESS_DIR])
        .unwrap_or_default()
        .lines()
        .map(String::from)
        .collect();
    paths.extend(files_under(root, WITNESS_DIR));
    let declared = |source: Option<String>| -> String {
        match source {
            None => "(none)".to_string(),
            Some(s) => {
                let w = witness_lib::parse(&s);
                let pending = w
                    .pending
                    .as_ref()
                    .map(|p| format!(" (pending {p})"))
                    .unwrap_or_default();
                format!("{}{pending}", w.declared())
            }
        }
    };
    #[derive(Serialize)]
    struct Change {
        witness: String,
        before: String,
        after: String,
    }
    let mut changes = vec![];
    for path in paths.iter().filter(|p| p.ends_with(".ty")) {
        let before = declared(git(&["show", &format!("{rev}:{path}")]));
        let after = declared(std::fs::read_to_string(root.join(path)).ok());
        if before != after {
            let name = path
                .strip_prefix(&format!("{WITNESS_DIR}/"))
                .unwrap_or(path)
                .trim_end_matches(".ty")
                .to_string();
            changes.push(Change {
                witness: name,
                before,
                after,
            });
        }
    }
    if json {
        println!("{}", serde_json::to_string_pretty(&changes).unwrap_or_default());
        return;
    }
    if changes.is_empty() {
        println!("No verdict changed since {rev}.");
        return;
    }
    println!("| Witness | Before | After |\n|---|---|---|");
    for c in &changes {
        println!("| {} | {} | {} |", c.witness, c.before, c.after);
    }
}

// ── typr ledger init ───────────────────────────────────────────────────────────

pub fn init() {
    let root = enter_root();
    let mut created: Vec<String> = vec![];
    let mut put = |rel: &str, content: &str| {
        let path = root.join(rel);
        if path.exists() {
            return;
        }
        if let Some(parent) = path.parent() {
            let _ = std::fs::create_dir_all(parent);
        }
        match std::fs::write(&path, content) {
            Ok(()) => created.push(rel.to_string()),
            Err(e) => die(&format!("cannot write {rel}: {e}")),
        }
    };
    put("spec/witnesses/.gitkeep", "");
    put("rfcs/0000-template.md", RFC_TEMPLATE);
    put("rfcs/README.md", RFCS_README);
    put("decisions/README.md", DECISIONS_README);
    put("cases/README.md", CASES_README);
    if created.is_empty() {
        println!("Nothing to create: the ledger is already set up.");
    } else {
        for c in &created {
            println!("created {c}");
        }
    }
}

// ── typr ledger status ─────────────────────────────────────────────────────────

pub fn status(json: bool) {
    let root = enter_root();
    let config = read_config(&root);
    let decisions = crate::decisions::infos(&root);
    let in_force: Vec<_> = decisions.iter().filter(|d| d.status == "accepted").collect();
    let witnessed = |id: &str| load_witnesses(&root, Some(id)).iter().any(|w| !w.parsed.is_malformed());
    let with_witness = in_force.iter().filter(|d| witnessed(&d.id)).count();
    let declared_prose = in_force.iter().filter(|d| d.prose && !witnessed(&d.id)).count();
    let undeclared = in_force.len() - with_witness - declared_prose;
    let prose_ratio = if in_force.is_empty() {
        0.0
    } else {
        (in_force.len() - with_witness) as f64 / in_force.len() as f64
    };

    let rfcs: Vec<(String, String)> = crate::decisions::rfc_statuses(&root);
    let in_flight: Vec<&(String, String)> = rfcs.iter().filter(|(_, s)| s == "draft" || s == "accepted").collect();
    let wip = config.wip.unwrap_or(DEFAULT_WIP);

    let cases = crate::cases::infos(&root);
    let open = cases.iter().filter(|c| c.status == "open").count();
    let tagged = cases.iter().filter(|c| !c.tags.is_empty()).count();
    let mut by_version: std::collections::BTreeMap<String, usize> = std::collections::BTreeMap::new();
    for c in &cases {
        if let Some(v) = &c.found_in {
            *by_version.entry(v.clone()).or_insert(0) += 1;
        }
    }
    let found_in_total: usize = by_version.values().sum();
    let (escaped, measured) = escape_counts(&cases);

    let witnesses = load_witnesses(&root, None);
    let contracts = contracts(&root);
    let outcomes: Vec<Outcome> = witnesses.iter().map(|w| evaluate(&root, w, &contracts)).collect();

    if json {
        let value = serde_json::json!({
            "rfcs_in_flight": in_flight.iter().map(|(id, s)| serde_json::json!({"id": id, "status": s})).collect::<Vec<_>>(),
            "wip_limit": wip,
            "decisions_in_force": in_force.len(),
            "with_witness": with_witness,
            "declared_prose": declared_prose,
            "undeclared_without_witness": undeclared,
            "prose_ratio": prose_ratio,
            "cases": cases.len(),
            "cases_open": open,
            "cases_tagged": tagged,
            "cases_found_in": by_version,
            "escaped": escaped,
            "escape_measured": measured,
            "escape_rate": if measured == 0 { None } else { Some(escaped as f64 / measured as f64) },
            "witnesses": witnesses.len(),
            "witness_verdicts": summarize(&outcomes),
        });
        println!("{}", serde_json::to_string_pretty(&value).unwrap_or_default());
        return;
    }
    let over = if in_flight.len() > wip {
        format!("  {YELLOW}(limit {wip}){RESET}")
    } else {
        format!("  (limit {wip})")
    };
    println!("{BOLD}RFCs in flight{RESET}  {}{over}", in_flight.len());
    for (id, s) in &in_flight {
        println!("  {id}  {GREY}{s}{RESET}");
    }
    println!(
        "{BOLD}Decisions in force{RESET}  {}  with a witness: {with_witness}, declared prose: {declared_prose}, no witness yet: {undeclared}",
        in_force.len()
    );
    println!(
        "{BOLD}Prose ratio{RESET}  {:.0}%  (the share of decisions no program backs yet)",
        prose_ratio * 100.0
    );
    println!(
        "{BOLD}Witnesses{RESET}  {}{}",
        witnesses.len(),
        if outcomes.is_empty() {
            String::new()
        } else {
            format!("  ({})", summarize(&outcomes))
        }
    );
    println!("{BOLD}Cases{RESET}  {} ({open} open, {tagged} tagged)", cases.len());
    if found_in_total > 0 {
        let versions = by_version
            .iter()
            .map(|(v, n)| format!("{v}: {n}"))
            .collect::<Vec<_>>()
            .join(", ");
        println!("{BOLD}Found in{RESET}  {found_in_total} case(s) with `found_in` ({versions})");
    }
    if measured == 0 {
        println!("{BOLD}Escape rate{RESET}  not measured yet (a case needs both `found_in` and `shipped_in`)");
    } else {
        println!(
            "{BOLD}Escape rate{RESET}  {:.0}%  ({escaped} of {measured} measured case(s) were found in a release that already shipped the behaviour)",
            escaped as f64 / measured as f64 * 100.0
        );
    }
}

/// `x.y.z` as numbers, so `0.10.0` sorts after `0.9.0`. A tag like `v0.7.0` is accepted.
fn version_key(v: &str) -> Option<Vec<u64>> {
    v.trim()
        .trim_start_matches('v')
        .split('.')
        .map(|p| p.parse().ok())
        .collect()
}

/// (escaped, measured): over the cases that carry both `found_in` and `shipped_in`, how many were
/// found in a release at or after the one that shipped the behaviour.
fn escape_counts(cases: &[crate::cases::CaseInfo]) -> (usize, usize) {
    let mut escaped = 0;
    let mut measured = 0;
    for c in cases {
        let (Some(f), Some(s)) = (&c.found_in, &c.shipped_in) else {
            continue;
        };
        let (Some(f), Some(s)) = (version_key(f), version_key(s)) else {
            continue;
        };
        measured += 1;
        if f >= s {
            escaped += 1;
        }
    }
    (escaped, measured)
}

// ── spec.lock ──────────────────────────────────────────────────────────────────

#[derive(Debug)]
struct Lock {
    digest: String,
    authorized_by: Vec<String>,
}

fn read_lock(root: &Path) -> Result<Option<Lock>, String> {
    let Ok(text) = std::fs::read_to_string(root.join(LOCK_FILE)) else {
        return Ok(None);
    };
    let table: toml::Table = toml::from_str(&text).map_err(|e| format!("{LOCK_FILE}: {e}"))?;
    let version = table.get("version").and_then(|v| v.as_integer());
    if version != Some(LOCK_VERSION) {
        return Err(format!("{LOCK_FILE}: unsupported version {version:?}"));
    }
    let digest = table
        .get("digest")
        .and_then(|v| v.as_str())
        .ok_or_else(|| format!("{LOCK_FILE}: missing `digest`"))?
        .to_string();
    let authorized_by = table
        .get("authorized_by")
        .and_then(|v| v.as_array())
        .map(|a| a.iter().filter_map(|v| v.as_str().map(String::from)).collect())
        .unwrap_or_default();
    Ok(Some(Lock { digest, authorized_by }))
}

/// Whether a decision (`0046`) or an RFC (`RFC-0042`) is accepted: for an RFC, accepted or
/// implemented.
fn authorizes(root: &Path, id: &str) -> Result<(), String> {
    let status = crate::decisions::status_of(root, id)?;
    let ok = status == "accepted" || (id.to_uppercase().starts_with("RFC-") && status == "implemented");
    if ok {
        Ok(())
    } else {
        Err(format!("`{id}` is `{status}`, not accepted"))
    }
}

pub fn lock(by: Vec<String>) {
    let root = enter_root();
    if by.is_empty() {
        die("`typr ledger lock --by <id>…` needs the accepted decision(s) or RFC(s) that authorize the change");
    }
    for id in &by {
        if let Err(e) = authorizes(&root, id) {
            die(&format!("{e}: accept it first (`typr decision status {id} accepted`)"));
        }
    }
    if !root.join(SPEC_DIR).is_dir() {
        die("there is no spec/ to lock (`typr ledger init` creates it)");
    }
    let (digest, files) = spec_digest(&root);
    let quoted = by.iter().map(|b| format!("\"{b}\"")).collect::<Vec<_>>().join(", ");
    let text = format!(
        "# Written by `typr ledger lock`. Never edited by hand, never written by an agent.\n\
         version = {LOCK_VERSION}\n\
         digest = \"{digest}\"\n\
         files = {files}\n\
         authorized_by = [{quoted}]\n\
         locked_by = \"{}\"\n\
         date = \"{}\"\n",
        crate::decisions::author(),
        crate::cases::current_date()
    );
    if let Err(e) = std::fs::write(root.join(LOCK_FILE), text) {
        die(&format!("cannot write {LOCK_FILE}: {e}"));
    }
    println!(
        "Locked {files} file(s) under spec/ ({digest}), authorized by {}.",
        by.join(", ")
    );
    println!("Commit {LOCK_FILE} with the spec change, signed (`git commit -S`).");
}

// ── typr ledger check ──────────────────────────────────────────────────────────

#[derive(Debug, Default)]
struct Report {
    errors: Vec<String>,
    warnings: Vec<String>,
}

impl Report {
    fn error(&mut self, code: &str, headline: &str, details: &[String]) {
        self.errors.push(render(code, headline, details));
    }
    fn warning(&mut self, code: &str, headline: &str, details: &[String]) {
        self.warnings.push(render(code, headline, details));
    }
}

fn render(code: &str, headline: &str, details: &[String]) -> String {
    let mut out = format!("[{code}]{headline}");
    for d in details {
        out.push_str(&format!("\n   = {d}"));
    }
    out
}

pub fn check(verify: bool) {
    let root = enter_root();
    let report = run_checks(&root, verify);
    for w in &report.warnings {
        eprintln!("{YELLOW}warning{RESET}{w}");
    }
    for e in &report.errors {
        eprintln!("{RED}error{RESET}{e}");
    }
    if report.errors.is_empty() {
        println!("ledger OK ({} warning(s))", report.warnings.len());
    } else {
        eprintln!("{} error(s) in the ledger", report.errors.len());
        std::process::exit(1);
    }
}

fn run_checks(root: &Path, verify: bool) -> Report {
    let mut r = Report::default();
    let config = read_config(root);

    for problem in crate::decisions::problems(root) {
        r.error("decision", &format!(": {problem}"), &[]);
    }

    // L001, L002: the lock.
    let spec_exists = root.join(SPEC_DIR).is_dir() && !files_under(root, SPEC_DIR).is_empty();
    match read_lock(root) {
        Err(e) => r.error("L001", &format!(" {e}"), &[]),
        Ok(None) if spec_exists => r.error(
            "L001",
            ": spec/ has no spec.lock",
            &["help: a maintainer runs `typr ledger lock --by <id>` after accepting the decision".to_string()],
        ),
        Ok(None) => {}
        Ok(Some(lock)) => {
            let (digest, _) = spec_digest(root);
            if digest != lock.digest {
                r.error(
                    "L001",
                    ": spec/ changed since the last lock",
                    &[
                        format!("the lock covers {}; spec/ is now {digest}", lock.digest),
                        "help: a change to the spec is a decision. Record it (`typr decision add`), then a maintainer runs `typr ledger lock --by <id>`.".to_string(),
                    ],
                );
            }
            for id in &lock.authorized_by {
                match crate::decisions::status_of(root, id) {
                    Err(e) => r.error("L002", &format!(": spec.lock is authorized by {id}: {e}"), &[]),
                    Ok(_) => {
                        if let Err(e) = authorizes(root, id) {
                            r.error(
                                "L002",
                                &format!(": spec.lock is authorized by {id}, which is not accepted"),
                                &[
                                    e,
                                    format!("help: a maintainer accepts it (`typr decision status {id} accepted`) and locks again."),
                                ],
                            );
                        }
                    }
                }
            }
            if verify {
                verify_lock_commit(root, &mut r);
            }
        }
    }

    // L003: accepted decisions need a witness, or `prose = true`.
    let decisions = crate::decisions::infos(root);
    let witnesses = load_witnesses(root, None);
    for d in decisions.iter().filter(|d| d.status == "accepted") {
        let has_witness = witnesses.iter().any(|w| same_id(&w.folder, &d.id));
        let enforced = config.since.as_deref().is_some_and(|since| d.date.as_str() >= since);
        if !has_witness && !d.prose && enforced {
            r.error(
                "L003",
                &format!(": decision {} is accepted but has no witness", d.id),
                &[format!(
                    "help: add one under spec/witnesses/{}/, or set `prose = true` and say why.",
                    d.id
                )],
            );
        }
    }

    // L004, L007, L008, L009: the witnesses.
    let contracts = contracts(root);
    for w in &witnesses {
        let outcome = evaluate(root, w, &contracts);
        match outcome.verdict {
            "FAIL" => r.error(
                "L004",
                &format!(": witness {} failed", w.name),
                &[
                    w.path.clone(),
                    format!("declared: {}   {}", outcome.declared, outcome.reasons.join("; ")),
                    "help: either the code regressed (fix it), or the decision no longer holds (propose to supersede it, with the counter-example). Do not edit the witness.".to_string(),
                ],
            ),
            "MALFORMED" => r.error(
                "L008",
                &format!(": witness {} is malformed", w.name),
                &[w.path.clone(), outcome.reasons.join("; ")],
            ),
            _ => {}
        }
        if w.folder.to_uppercase().starts_with("RFC-") {
            continue;
        }
        match decisions.iter().find(|d| same_id(&w.folder, &d.id)) {
            None => r.error(
                "L009",
                &format!(
                    ": witness {} belongs to decision {}, which does not exist",
                    w.name, w.folder
                ),
                &[],
            ),
            Some(d) if d.status == "superseded" => r.error(
                "L007",
                &format!(
                    ": witness {} belongs to {}, superseded by {}",
                    w.name,
                    d.id,
                    d.superseded_by.as_deref().unwrap_or("?")
                ),
                &[format!(
                    "help: move it under spec/witnesses/{}/ with its new verdict, or delete it.",
                    d.superseded_by.as_deref().unwrap_or("<new id>")
                )],
            ),
            Some(_) => {}
        }
    }

    // L005, L006: warnings.
    let untagged: Vec<String> = crate::cases::infos(root)
        .into_iter()
        .filter(|c| c.tags.is_empty())
        .map(|c| c.name)
        .collect();
    // A catalogue that predates the ledger has them all untagged: say it once, not 149 times.
    if untagged.len() > UNTAGGED_LISTED {
        r.warning(
            "L005",
            &format!(": {} cases have no tags (first: {})", untagged.len(), untagged[0]),
            &["help: tag them as they are touched (`tags = [...]` in case.toml)".to_string()],
        );
    } else {
        for name in &untagged {
            r.warning("L005", &format!(": case {name} has no tags"), &[]);
        }
    }
    let in_flight = crate::decisions::rfc_statuses(root)
        .iter()
        .filter(|(_, s)| s == "draft" || s == "accepted")
        .count();
    let wip = config.wip.unwrap_or(DEFAULT_WIP);
    if in_flight > wip {
        r.warning(
            "L006",
            &format!(": {in_flight} RFCs in flight, above the limit of {wip} (`typr.toml [ledger] wip`)"),
            &[],
        );
    }
    r
}

/// `git verify-commit` on the last commit that touched `spec.lock`.
fn verify_lock_commit(root: &Path, r: &mut Report) {
    let git = |args: &[&str]| Command::new("git").args(args).current_dir(root).output().ok();
    let last = git(&["log", "-1", "--format=%H", "--", LOCK_FILE])
        .filter(|o| o.status.success())
        .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_string())
        .unwrap_or_default();
    if last.is_empty() {
        r.error(
            "L010",
            &format!(": {LOCK_FILE} is not committed, so its signature cannot be verified"),
            &[],
        );
        return;
    }
    let verified = git(&["verify-commit", &last]).is_some_and(|o| o.status.success());
    if !verified {
        r.error(
            "L010",
            &format!(
                ": the last commit that touched {LOCK_FILE} ({}) is not signed",
                &last[..last.len().min(10)]
            ),
            &["help: sign it (`git commit -S`); the lock records who may change the state.".to_string()],
        );
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn escape_rate_counts_cases_found_after_shipping() {
        let case = |f: Option<&str>, s: Option<&str>| crate::cases::CaseInfo {
            name: "c".into(),
            status: "fixed".into(),
            tags: vec![],
            found_in: f.map(String::from),
            shipped_in: s.map(String::from),
        };
        let cases = vec![
            case(Some("0.10.0"), Some("0.9.0")), // escaped, and 0.10 sorts after 0.9
            case(Some("0.8.0"), Some("0.9.0")),  // found before it shipped
            case(Some("0.7.0"), None),           // not measurable
            case(None, Some("0.7.0")),           // not measurable
        ];
        assert_eq!(escape_counts(&cases), (1, 2));
    }

    use super::*;

    struct TempRoot(PathBuf);

    impl TempRoot {
        fn new() -> Self {
            let path = crate::cases::unique_tmp();
            std::fs::create_dir_all(&path).unwrap();
            TempRoot(path)
        }
        fn write(&self, rel: &str, content: &str) {
            let path = self.0.join(rel);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, content).unwrap();
        }
    }

    impl Drop for TempRoot {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    const DECISION: &str = "+++\ntitle = \"Names\"\nstatus = \"accepted\"\ndate = \"2026-12-03\"\n+++\n## Decision\n\nA lowercase name is not a type.\n";

    fn codes(report: &Report) -> Vec<String> {
        report
            .errors
            .iter()
            .chain(&report.warnings)
            .filter_map(|e| e.split(']').next().map(|c| c.trim_start_matches('[').to_string()))
            .collect()
    }

    #[test]
    fn the_digest_follows_paths_and_contents() {
        let root = TempRoot::new();
        root.write("spec/a.spec.ty", "type Meters <- int;\n");
        let (one, n) = spec_digest(&root.0);
        assert_eq!(n, 1);
        assert!(one.starts_with("sha256:") && one.len() == 7 + 64);
        assert_eq!(spec_digest(&root.0).0, one);
        root.write("spec/a.spec.ty", "type Meters <- num;\n");
        assert_ne!(spec_digest(&root.0).0, one);
    }

    #[test]
    fn config_reads_since_and_wip() {
        let root = TempRoot::new();
        assert_eq!(read_config(&root.0), LedgerConfig::default());
        root.write("typr.toml", "[ledger]\nsince = \"2026-12-01\"\nwip = 3\n");
        assert_eq!(
            read_config(&root.0),
            LedgerConfig {
                since: Some("2026-12-01".into()),
                wip: Some(3)
            }
        );
    }

    #[test]
    fn ids_match_in_every_short_form() {
        assert!(same_id("0037", "37") && same_id("0037", "0037-x") && same_id("RFC-0042", "rfc-0042"));
        assert!(!same_id("0037", "0038") && !same_id("RFC-0042", "42"));
    }

    #[test]
    fn a_clean_ledger_passes_and_a_changed_spec_fails_l001() {
        let root = TempRoot::new();
        root.write("decisions/0001-names.md", DECISION);
        root.write(
            "spec/witnesses/0001/lowercase.ty",
            "#@witness 0001\n#@expect rejects T057\ntype Fab <- fab;\n",
        );
        root.write("spec/a.spec.ty", "type Meters <- int;\n");
        let r = run_checks(&root.0, false);
        assert_eq!(codes(&r), vec!["L001"], "no lock yet: {:?}", r.errors);

        let (digest, files) = spec_digest(&root.0);
        root.write(
            "spec.lock",
            &format!("version = 1\ndigest = \"{digest}\"\nfiles = {files}\nauthorized_by = [\"0001\"]\n"),
        );
        let r = run_checks(&root.0, false);
        assert!(r.errors.is_empty(), "{:?}", r.errors);

        root.write("spec/a.spec.ty", "type Meters <- num;\n");
        let r = run_checks(&root.0, false);
        assert_eq!(codes(&r), vec!["L001"], "{:?}", r.errors);
    }

    #[test]
    fn l002_refuses_a_lock_authorized_by_a_proposed_decision() {
        let root = TempRoot::new();
        root.write("decisions/0001-names.md", &DECISION.replace("accepted", "proposed"));
        root.write("spec/a.spec.ty", "type Meters <- int;\n");
        let (digest, _) = spec_digest(&root.0);
        root.write(
            "spec.lock",
            &format!("version = 1\ndigest = \"{digest}\"\nauthorized_by = [\"0001\", \"0099\"]\n"),
        );
        let r = run_checks(&root.0, false);
        assert_eq!(codes(&r), vec!["L002", "L002"], "{:?}", r.errors);
    }

    #[test]
    fn l003_is_enforced_only_from_the_adoption_date() {
        let root = TempRoot::new();
        root.write("decisions/0001-names.md", DECISION);
        assert!(
            run_checks(&root.0, false).errors.is_empty(),
            "no `since`: counted, not failed"
        );
        root.write("typr.toml", "[ledger]\nsince = \"2026-12-01\"\n");
        assert_eq!(codes(&run_checks(&root.0, false)), vec!["L003"]);
        root.write("typr.toml", "[ledger]\nsince = \"2027-01-01\"\n");
        assert!(
            run_checks(&root.0, false).errors.is_empty(),
            "older decisions are exempt"
        );
        root.write("typr.toml", "[ledger]\nsince = \"2026-12-01\"\n");
        root.write(
            "decisions/0001-names.md",
            &DECISION.replace("+++\n##", "prose = true\n+++\n##"),
        );
        assert!(
            run_checks(&root.0, false).errors.is_empty(),
            "prose = true is a declared exemption"
        );
    }

    #[test]
    fn a_failing_witness_is_l004_and_a_superseded_owner_is_l007() {
        let root = TempRoot::new();
        root.write("decisions/0001-names.md", DECISION);
        root.write(
            "spec/witnesses/0001/wrong.ty",
            "#@witness 0001\n#@expect compiles\ntype Fab <- fab;\n",
        );
        root.write(
            "spec/witnesses/0001/waiting.ty",
            "#@witness 0001\n#@expect compiles\n#@pending RFC-0099\ntype Fab <- fab;\n",
        );
        root.write("spec/witnesses/0001/bad.ty", "type Fab <- fab;\n");
        root.write(
            "spec/witnesses/0007/orphan.ty",
            "#@witness 0007\n#@expect compiles\nlet x <- 1;\n",
        );
        let mut found = codes(&run_checks(&root.0, false));
        found.sort();
        // no lock but spec/ has files: L001; wrong: L004; bad: L008; orphan: L009
        assert_eq!(found, vec!["L001", "L004", "L008", "L009"], "{found:?}");

        root.write(
            "decisions/0001-names.md",
            &DECISION
                .replace("accepted", "superseded")
                .replace("date", "superseded_by = \"0002\"\ndate"),
        );
        let found = codes(&run_checks(&root.0, false));
        assert!(found.contains(&"L007".to_string()), "{found:?}");
    }

    #[test]
    fn untagged_cases_and_too_many_rfcs_are_warnings() {
        let root = TempRoot::new();
        for n in 1..=3 {
            root.write(&format!("rfcs/000{n}-x.md"), "- **Status:** draft\n\n# X\n");
        }
        root.write("cases/0001-x/case.toml", "title = \"x\"\n");
        let r = run_checks(&root.0, false);
        assert!(r.errors.is_empty(), "{:?}", r.errors);
        assert_eq!(codes(&r), vec!["L005", "L006"]);
    }

    #[test]
    fn lock_authorization_needs_an_accepted_decision_or_rfc() {
        let root = TempRoot::new();
        root.write("decisions/0001-names.md", DECISION);
        root.write("decisions/0002-draft.md", &DECISION.replace("accepted", "proposed"));
        root.write("rfcs/0042-thing.md", "- **Status:** implemented (develop)\n\n# Thing\n");
        root.write("rfcs/0043-other.md", "- **Status:** draft\n\n# Other\n");
        assert!(authorizes(&root.0, "0001").is_ok());
        assert!(authorizes(&root.0, "0002").is_err());
        assert!(authorizes(&root.0, "RFC-0042").is_ok());
        assert!(authorizes(&root.0, "RFC-0043").is_err());
        assert!(authorizes(&root.0, "0099").is_err());
    }

    #[test]
    fn witnesses_are_found_by_folder_and_judged_with_contracts() {
        let root = TempRoot::new();
        root.write("spec/dist.spec.ty", "type Meters <- num & (>= 0);\n");
        root.write(
            "spec/witnesses/0003/negative.ty",
            "#@witness 0003\n#@expect rejects T001\nlet d: Meters <- -1.5;\n",
        );
        root.write(
            "spec/witnesses/0004/mismatch.ty",
            "#@witness 0009\n#@expect compiles\nlet x <- 1;\n",
        );
        let ws = load_witnesses(&root.0, None);
        assert_eq!(ws.len(), 2);
        let contracts = contracts(&root.0);
        let negative = ws.iter().find(|w| w.folder == "0003").unwrap();
        assert_eq!(evaluate(&root.0, negative, &contracts).verdict, "PASS");
        let mismatch = ws.iter().find(|w| w.folder == "0004").unwrap();
        assert_eq!(evaluate(&root.0, mismatch, &contracts).verdict, "MALFORMED");
        assert_eq!(load_witnesses(&root.0, Some("3")).len(), 1);
    }

    #[test]
    fn vendored_templates_match_the_repository() {
        let repo = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        for (rel, vendored) in [
            ("rfcs/0000-template.md", RFC_TEMPLATE),
            ("rfcs/README.md", RFCS_README),
            ("decisions/README.md", DECISIONS_README),
            ("cases/README.md", CASES_README),
        ] {
            if let Ok(canonical) = std::fs::read_to_string(repo.join(rel)) {
                assert_eq!(
                    vendored, canonical,
                    "crates/typr-cli/configs/ledger/ is out of sync with {rel}: copy it over"
                );
            }
        }
    }

    #[test]
    fn the_rfc_template_has_a_verdict_changes_section() {
        assert!(RFC_TEMPLATE.contains("## Verdict changes"));
    }
}
