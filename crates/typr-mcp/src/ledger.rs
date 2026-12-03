//! Witnesses and ledger documents (rfcs/0037-project-ledger.md).
//!
//! A **witness** is a small TypR program with a declared verdict in a header of `#@` comment
//! lines, before any code:
//!
//! ```text
//! #@witness 0037
//! #@expect rejects T057
//! type Fab <- fab;
//! ```
//!
//! This module parses that header and judges it against the compiler, in process: it is shared
//! by the MCP `witness` tool and by `typr ledger verdicts`, so both give the same answer. The one
//! verdict it cannot judge alone is `#@expect runs`, which needs R: the CLI runs the program in
//! the `cases/` sandbox and passes the captured output to [`judge`]; the MCP answers
//! `unsupported_in_mcp`.
//!
//! [`lint`] checks the shape of a decision, an RFC, a case or a witness before it is written,
//! for the `ledger_lint` tool. It reads text only, never the filesystem (decisions 0009, 0020).

use schemars::JsonSchema;
use serde::Serialize;

/// `#@expect …`: what the program must do.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(tag = "kind", content = "codes", rename_all = "snake_case")]
pub enum Expect {
    /// The program type-checks.
    Compiles,
    /// The program does not compile, and each listed code is among its diagnostics.
    Rejects(Vec<String>),
    /// The program is built and executed with R (CLI only).
    Runs,
}

impl std::fmt::Display for Expect {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Expect::Compiles => write!(f, "compiles"),
            Expect::Rejects(codes) => write!(f, "rejects {}", codes.join(" ")),
            Expect::Runs => write!(f, "runs"),
        }
    }
}

/// A parsed witness header. `problems` is non-empty when the header is malformed.
#[derive(Debug, Clone, Default, Serialize, JsonSchema)]
pub struct Witness {
    /// `#@witness <id>`: the decision (`0037`) or RFC (`RFC-0042`) it belongs to.
    pub id: Option<String>,
    pub expect: Option<Expect>,
    pub stdout_contains: Vec<String>,
    pub stdout_lacks: Vec<String>,
    pub emits: Vec<String>,
    pub emits_not: Vec<String>,
    /// `#@pending <id>`: expected to fail until that RFC or decision is implemented.
    pub pending: Option<String>,
    pub problems: Vec<String>,
}

impl Witness {
    pub fn is_malformed(&self) -> bool {
        !self.problems.is_empty()
    }

    /// The `#@expect` line as written, for reports (`rejects T057`).
    pub fn declared(&self) -> String {
        self.expect
            .as_ref()
            .map(|e| e.to_string())
            .unwrap_or_else(|| "?".to_string())
    }
}

/// Whether `source` starts with a `#@witness` header (ignoring leading blank lines).
pub fn has_header(source: &str) -> bool {
    source
        .lines()
        .map(str::trim)
        .find(|l| !l.is_empty())
        .is_some_and(|l| l.starts_with("#@"))
}

/// Parses the header. Never fails: what is wrong ends up in `problems`.
pub fn parse(source: &str) -> Witness {
    let mut w = Witness::default();
    let mut expects = 0;
    let header = source
        .lines()
        .map(str::trim)
        .skip_while(|l| l.is_empty())
        .take_while(|l| l.starts_with("#@"));
    for line in header {
        let rest = &line[2..];
        let (directive, value) = match rest.split_once(char::is_whitespace) {
            Some((d, v)) => (d, v.trim()),
            None => (rest, ""),
        };
        match directive {
            "witness" => {
                if w.id.is_some() {
                    w.problems.push("`#@witness` appears twice".into());
                } else if value.is_empty() || value.contains(char::is_whitespace) {
                    w.problems
                        .push("`#@witness` needs one id (`0037` or `RFC-0042`)".into());
                } else {
                    w.id = Some(value.to_string());
                }
            }
            "expect" => {
                expects += 1;
                let mut words = value.split_whitespace();
                w.expect = match words.next() {
                    Some("compiles") if words.next().is_none() => Some(Expect::Compiles),
                    Some("runs") if words.next().is_none() => Some(Expect::Runs),
                    Some("rejects") => {
                        let codes: Vec<String> = words.map(str::to_uppercase).collect();
                        if codes.is_empty() {
                            w.problems
                                .push("`#@expect rejects` needs at least one diagnostic code".into());
                        }
                        for code in &codes {
                            if !typr_core::components::error_message::typr_error::is_known_code(code) {
                                w.problems.push(format!(
                                    "unknown diagnostic code `{code}` (not one the compiler declares)"
                                ));
                            }
                        }
                        Some(Expect::Rejects(codes))
                    }
                    _ => {
                        w.problems.push(format!(
                            "`#@expect {value}`: expected `compiles`, `rejects <CODE>…` or `runs`"
                        ));
                        None
                    }
                };
            }
            "stdout-contains" | "stdout-lacks" | "emits" | "emits-not" => match unquote(value) {
                Some(text) => match directive {
                    "stdout-contains" => w.stdout_contains.push(text),
                    "stdout-lacks" => w.stdout_lacks.push(text),
                    "emits" => w.emits.push(text),
                    _ => w.emits_not.push(text),
                },
                None => w.problems.push(format!(
                    "`#@{directive}` needs a quoted string, as in `#@{directive} \"text\"`"
                )),
            },
            "pending" => {
                if w.pending.is_some() {
                    w.problems.push("`#@pending` appears twice".into());
                } else if value.is_empty() {
                    w.problems
                        .push("`#@pending` needs the RFC or decision that will make it pass".into());
                } else {
                    w.pending = Some(value.to_string());
                }
            }
            "case" => {} // a `#@case` marker, not a witness directive
            other => w.problems.push(format!("unknown directive `#@{other}`")),
        }
    }
    if w.id.is_none() {
        w.problems.push("missing `#@witness <id>`".into());
    }
    match expects {
        0 => w.problems.push("missing `#@expect`".into()),
        1 => {}
        _ => w.problems.push("`#@expect` appears more than once".into()),
    }
    let runs = w.expect == Some(Expect::Runs);
    if !runs && !(w.stdout_contains.is_empty() && w.stdout_lacks.is_empty()) {
        w.problems
            .push("`#@stdout-contains`/`#@stdout-lacks` only go with `#@expect runs`".into());
    }
    if matches!(w.expect, Some(Expect::Rejects(_))) && !(w.emits.is_empty() && w.emits_not.is_empty()) {
        w.problems
            .push("`#@emits`/`#@emits-not` go with `compiles` or `runs`: a rejected program emits nothing".into());
    }
    w
}

/// `"text"` → `text`, with `\"` and `\\` unescaped. `None` when not quoted.
fn unquote(value: &str) -> Option<String> {
    let inner = value.strip_prefix('"')?.strip_suffix('"')?;
    let mut out = String::new();
    let mut chars = inner.chars();
    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.next() {
                Some('n') => out.push('\n'),
                Some('t') => out.push('\t'),
                Some(other) => out.push(other),
                None => out.push('\\'),
            }
        } else {
            out.push(c);
        }
    }
    Some(out)
}

/// What the compiler did with a witness.
#[derive(Debug, Clone, Serialize, JsonSchema)]
pub struct Observed {
    /// The program type-checks (warnings allowed).
    pub ok: bool,
    /// Every diagnostic code, errors then warnings.
    pub codes: Vec<String>,
    /// The program's own generated R (the standard library left out), when it was transpiled.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub r_code: Option<String>,
}

/// The witness with every contract file in scope, the way `std` is: contracts first.
fn with_contracts(source: &str, contracts: &[String]) -> String {
    // The `#@` header lines are blanked (not removed, so line numbers hold): comments reach the
    // generated R, and an `#@emits-not` rule would otherwise match its own text.
    let mut in_header = true;
    let code: Vec<&str> = source
        .lines()
        .map(|l| {
            let t = l.trim();
            if in_header && (t.is_empty() || t.starts_with("#@")) {
                ""
            } else {
                in_header = false;
                l
            }
        })
        .collect();
    let code = code.join("\n");
    if contracts.is_empty() {
        return code;
    }
    let mut all = contracts.join("\n");
    all.push('\n');
    all.push_str(&code);
    all
}

/// Type-checks the witness (with `contracts` in scope) and, when `emits` rules need it, builds it.
pub fn observe(source: &str, contracts: &[String], transpile: bool) -> Observed {
    let program = with_contracts(source, contracts);
    let checked = crate::check_source_as(&program, "witness.ty");
    let mut codes: Vec<String> = checked.diagnostics.iter().map(|d| d.code.clone()).collect();
    codes.extend(checked.warnings.iter().map(|d| d.code.clone()));
    let r_code = if transpile && checked.ok {
        let built = crate::build_source(&program);
        Some(
            built
                .r_code
                .split("# === Main Code ===\n")
                .nth(1)
                .unwrap_or("")
                .to_string(),
        )
    } else {
        None
    };
    Observed {
        ok: checked.ok,
        codes,
        r_code,
    }
}

/// What an R run of a `runs` witness produced (CLI only).
pub struct RunOutput<'a> {
    pub success: bool,
    pub stdout: &'a str,
}

/// Whether the declared verdict holds, with the reasons it does not. `run` is required for
/// `#@expect runs`; without it the result says so.
pub fn judge(w: &Witness, observed: &Observed, run: Option<&RunOutput>) -> (bool, Vec<String>) {
    let mut reasons = vec![];
    match &w.expect {
        None => reasons.push("no `#@expect`".to_string()),
        Some(Expect::Compiles) => {
            if !observed.ok {
                reasons.push(format!("observed: rejects {}", observed.codes.join(" ")));
            }
        }
        Some(Expect::Rejects(codes)) => {
            if observed.ok {
                reasons.push("observed: compiles".to_string());
            } else {
                let missing: Vec<&String> = codes.iter().filter(|c| !observed.codes.contains(c)).collect();
                if !missing.is_empty() {
                    reasons.push(format!(
                        "observed: rejects {} (missing {})",
                        observed.codes.join(" "),
                        missing.iter().map(|c| c.as_str()).collect::<Vec<_>>().join(" ")
                    ));
                }
            }
        }
        Some(Expect::Runs) => {
            if !observed.ok {
                reasons.push(format!("observed: rejects {}", observed.codes.join(" ")));
            } else {
                match run {
                    None => reasons.push("`runs` needs R: use `typr ledger verdicts`".to_string()),
                    Some(out) => {
                        if !out.success {
                            reasons.push("the R run failed".to_string());
                        }
                        for s in &w.stdout_contains {
                            if !out.stdout.contains(s.as_str()) {
                                reasons.push(format!("stdout lacks \"{s}\""));
                            }
                        }
                        for s in &w.stdout_lacks {
                            if out.stdout.contains(s.as_str()) {
                                reasons.push(format!("stdout contains \"{s}\""));
                            }
                        }
                    }
                }
            }
        }
    }
    if observed.ok {
        let r = observed.r_code.as_deref().unwrap_or("");
        for s in &w.emits {
            if !r.contains(s.as_str()) {
                reasons.push(format!("generated R lacks \"{s}\""));
            }
        }
        for s in &w.emits_not {
            if r.contains(s.as_str()) {
                reasons.push(format!("generated R contains \"{s}\""));
            }
        }
    }
    (reasons.is_empty(), reasons)
}

/// The verdict `typr ledger verdicts` reports.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "SCREAMING_SNAKE_CASE")]
pub enum Verdict {
    /// The declared verdict holds.
    Pass,
    /// Marked `#@pending`, fails as expected.
    Pending,
    /// Marked `#@pending`, but now holds: the human may remove the marker.
    Ready,
    /// Not pending, and the declared verdict does not hold. Fails CI.
    Fail,
    /// Missing or contradictory directives, unknown code. Fails CI.
    Malformed,
}

impl Verdict {
    pub fn of(w: &Witness, holds: bool) -> Verdict {
        match (w.is_malformed(), w.pending.is_some(), holds) {
            (true, _, _) => Verdict::Malformed,
            (false, true, true) => Verdict::Ready,
            (false, true, false) => Verdict::Pending,
            (false, false, true) => Verdict::Pass,
            (false, false, false) => Verdict::Fail,
        }
    }

    pub fn fails_ci(self) -> bool {
        matches!(self, Verdict::Fail | Verdict::Malformed)
    }

    pub fn as_str(self) -> &'static str {
        match self {
            Verdict::Pass => "PASS",
            Verdict::Pending => "PENDING",
            Verdict::Ready => "READY",
            Verdict::Fail => "FAIL",
            Verdict::Malformed => "MALFORMED",
        }
    }
}

/// The `witness` tool's answer.
#[derive(Debug, Serialize, JsonSchema)]
pub struct WitnessResult {
    /// The parsed header.
    pub declared: Witness,
    /// What the compiler did; absent when the header is malformed.
    pub observed: Option<Observed>,
    /// The declared verdict holds.
    pub agrees: bool,
    /// PASS, PENDING, READY, FAIL or MALFORMED, as `typr ledger verdicts` would report it.
    pub verdict: Option<Verdict>,
    /// Why it does not agree.
    pub reasons: Vec<String>,
    /// `#@expect runs` and the `stdout` rules need R: run `typr ledger verdicts` instead.
    pub unsupported_in_mcp: bool,
}

/// The in-memory judgement behind the `witness` tool.
pub fn check_witness(source: &str, contracts: &[String]) -> WitnessResult {
    let declared = parse(source);
    if declared.is_malformed() {
        let reasons = declared.problems.clone();
        return WitnessResult {
            declared,
            observed: None,
            agrees: false,
            verdict: Some(Verdict::Malformed),
            reasons,
            unsupported_in_mcp: false,
        };
    }
    let transpile = !(declared.emits.is_empty() && declared.emits_not.is_empty());
    let observed = observe(source, contracts, transpile);
    if declared.expect == Some(Expect::Runs) {
        return WitnessResult {
            declared,
            observed: Some(observed),
            agrees: false,
            verdict: None,
            reasons: vec!["`#@expect runs` needs R: run `typr ledger verdicts` instead".to_string()],
            unsupported_in_mcp: true,
        };
    }
    let (holds, reasons) = judge(&declared, &observed, None);
    WitnessResult {
        verdict: Some(Verdict::of(&declared, holds)),
        declared,
        observed: Some(observed),
        agrees: holds,
        reasons,
        unsupported_in_mcp: false,
    }
}

// ── Shape checks on ledger documents (`ledger_lint`) ───────────────────────────

/// One shape problem in a document.
#[derive(Debug, Serialize, JsonSchema, PartialEq, Eq)]
pub struct LintIssue {
    /// `error` (the CLI's checks would reject it) or `warning`.
    pub severity: String,
    pub message: String,
}

fn error(message: impl Into<String>) -> LintIssue {
    LintIssue {
        severity: "error".into(),
        message: message.into(),
    }
}

fn warning(message: impl Into<String>) -> LintIssue {
    LintIssue {
        severity: "warning".into(),
        message: message.into(),
    }
}

/// The front-matter keys `typr decision` accepts (`Meta` in typr-cli's `decisions.rs`).
const DECISION_KEYS: &[&str] = &[
    "title",
    "status",
    "date",
    "tags",
    "docs",
    "supersedes",
    "superseded_by",
    "proposed_by",
    "validated_by",
    "origin",
    "prose",
];
const DECISION_STATUSES: &[&str] = &["proposed", "accepted", "rejected", "deprecated", "superseded"];
const CASE_STATUSES: &[&str] = &["open", "fixed", "wontfix"];

/// A Markdown section's text, HTML comments removed: an untouched template counts as empty.
pub fn section_text(body: &str, heading: &str) -> String {
    let mut text = String::new();
    let mut inside = false;
    for line in body.lines() {
        if line.starts_with("## ") {
            inside = line.trim() == heading;
        } else if inside {
            text.push_str(line);
            text.push('\n');
        }
    }
    while let (Some(open), Some(close)) = (text.find("<!--"), text.find("-->")) {
        if close < open {
            break;
        }
        text.replace_range(open..close + 3, "");
    }
    text.trim().to_string()
}

/// Whether `who` is `agent` or `human:<name>`.
pub fn valid_author(who: &str) -> bool {
    who == "agent" || who.strip_prefix("human:").is_some_and(|n| !n.trim().is_empty())
}

/// Whether `origin` is shaped like `RFC-0042`, `case:0151` or `spec`.
pub fn valid_origin_shape(origin: &str) -> bool {
    origin == "spec"
        || origin
            .get(..4)
            .is_some_and(|p| p.eq_ignore_ascii_case("RFC-") && origin.len() > 4)
        || origin.strip_prefix("case:").is_some_and(|n| !n.is_empty())
}

fn lint_decision(text: &str) -> Vec<LintIssue> {
    let mut issues = vec![];
    let mut lines = text.split_inclusive('\n');
    if lines.next().map(str::trim) != Some("+++") {
        return vec![error("does not start with a `+++` front matter")];
    }
    let mut front = String::new();
    let mut consumed = text.split_inclusive('\n').next().map(str::len).unwrap_or(0);
    let mut closed = false;
    for line in lines {
        consumed += line.len();
        if line.trim() == "+++" {
            closed = true;
            break;
        }
        front.push_str(line);
    }
    if !closed {
        return vec![error("front matter is never closed by `+++`")];
    }
    let body = &text[consumed..];
    let table: toml::Table = match toml::from_str(&front) {
        Ok(t) => t,
        Err(e) => return vec![error(format!("invalid front matter: {e}"))],
    };
    for key in table.keys() {
        if !DECISION_KEYS.contains(&key.as_str()) {
            issues.push(error(format!("unknown front-matter field `{key}`")));
        }
    }
    let string = |key: &str| table.get(key).and_then(|v| v.as_str());
    for key in ["title", "status", "date"] {
        if string(key).is_none() {
            issues.push(error(format!("missing `{key}`")));
        }
    }
    let status = string("status").unwrap_or("");
    if !status.is_empty() && !DECISION_STATUSES.contains(&status) {
        issues.push(error(format!("unknown status `{status}`")));
    }
    match string("proposed_by") {
        None => issues.push(warning(
            "missing `proposed_by` (\"agent\" or \"human:<name>\"): who drafted it",
        )),
        Some(who) if !valid_author(who) => issues.push(error(format!(
            "`proposed_by = \"{who}\"`: expected \"agent\" or \"human:<name>\""
        ))),
        Some(_) => {}
    }
    if let Some(who) = string("validated_by") {
        if !who.starts_with("human:") || !valid_author(who) {
            issues.push(error(format!(
                "`validated_by = \"{who}\"`: only a human validates (\"human:<name>\")"
            )));
        }
    }
    let origins: Vec<&str> = table
        .get("origin")
        .and_then(|v| v.as_array())
        .map(|a| a.iter().filter_map(|v| v.as_str()).collect())
        .unwrap_or_default();
    for o in &origins {
        if !valid_origin_shape(o) {
            issues.push(error(format!(
                "origin `{o}`: expected an RFC id (`RFC-0042`), `case:0151` or `spec`"
            )));
        }
    }
    if status == "accepted" {
        if section_text(body, "## Decision").is_empty() {
            issues.push(error("accepted, but its `## Decision` section is empty"));
        }
        if string("proposed_by") == Some("agent") && string("validated_by").is_none() {
            issues.push(error("accepted and proposed by an agent, but `validated_by` is empty"));
        }
    }
    if origins.iter().any(|o| o.to_uppercase().starts_with("RFC-")) && section_text(body, "## User impact").is_empty() {
        issues.push(error("its origin names an RFC, so it needs a `## User impact` section"));
    }
    for heading in [
        "## Context",
        "## Decision",
        "## Alternatives considered",
        "## Consequences",
    ] {
        if !body.lines().any(|l| l.trim() == heading) {
            issues.push(warning(format!("no `{heading}` section")));
        }
    }
    let prose = table.get("prose").and_then(|v| v.as_bool()).unwrap_or(false);
    if !prose {
        issues.push(warning(
            "propose a witness under spec/witnesses/<id>/, or set `prose = true` and say why no program can express it",
        ));
    }
    issues
}

const RFC_SECTIONS: &[&str] = &[
    "## Summary",
    "## Motivation",
    "## Guide-level explanation",
    "## Reference-level explanation",
    "## Verdict changes",
    "## Gradual typing",
    "## Drawbacks",
    "## Rationale and alternatives",
    "## Prior art",
    "## Unresolved questions",
    "## Future possibilities",
];

fn lint_rfc(text: &str) -> Vec<LintIssue> {
    let mut issues = vec![];
    for field in ["Status", "RFC PR", "Start date"] {
        if !text.lines().any(|l| l.starts_with(&format!("- **{field}:**"))) {
            issues.push(error(format!("missing header line `- **{field}:** …`")));
        }
    }
    if !text.lines().any(|l| l.starts_with("# ")) {
        issues.push(error("missing a `# Title`"));
    }
    for heading in RFC_SECTIONS {
        if !text.lines().any(|l| l.trim() == *heading) {
            let severity = if *heading == "## Verdict changes" {
                warning(format!(
                    "no `{heading}` section: list the witnesses whose verdict changes, and the new ones with `#@pending`"
                ))
            } else {
                warning(format!("no `{heading}` section"))
            };
            issues.push(severity);
        }
    }
    // Witnesses written out in the RFC (fenced blocks starting with `#@witness`).
    for block in text.split("```").skip(1).step_by(2) {
        let code = block.split_once('\n').map(|(_, c)| c).unwrap_or("");
        if code.trim_start().starts_with("#@witness") {
            let w = parse(code);
            for p in &w.problems {
                issues.push(error(format!("witness in the RFC: {p}")));
            }
            if w.pending.is_none() && !w.is_malformed() {
                issues.push(warning(
                    "a witness in an RFC should carry `#@pending RFC-NNNN` until the RFC is implemented",
                ));
            }
        }
    }
    issues
}

fn lint_case(text: &str) -> Vec<LintIssue> {
    let table: toml::Table = match toml::from_str(text) {
        Ok(t) => t,
        Err(e) => return vec![error(format!("invalid case.toml: {e}"))],
    };
    let mut issues = vec![];
    let string = |key: &str| table.get(key).and_then(|v| v.as_str());
    if string("title").is_none_or(|t| t.trim().is_empty() || t.starts_with("TODO")) {
        issues.push(error("missing a real `title`"));
    }
    if let Some(cmd) = string("cmd") {
        if !["build", "check", "debug", "run"].contains(&cmd) {
            issues.push(error(format!("`cmd = \"{cmd}\"`: expected build, check, debug or run")));
        }
    }
    if let Some(status) = string("status") {
        if !CASE_STATUSES.contains(&status) {
            issues.push(error(format!("unknown status `{status}`")));
        }
    }
    let tags = table
        .get("tags")
        .and_then(|v| v.as_array())
        .map(|a| a.len())
        .unwrap_or(0);
    if tags == 0 {
        issues.push(warning("no `tags` (use the vocabulary of `typr decision list --json`)"));
    }
    if table.get("decisions").is_none() {
        issues.push(warning(
            "no `decisions`: which decisions does this case put to the test?",
        ));
    }
    if string("found_in").is_none() {
        issues.push(warning("no `found_in`: the version in which it was observed"));
    }
    if string("found_in").is_some() && string("shipped_in").is_none() {
        issues.push(warning(
            "no `shipped_in`: the version that shipped the behaviour (needed for the escape rate)",
        ));
    }
    issues
}

fn lint_witness(text: &str) -> Vec<LintIssue> {
    if !has_header(text) {
        return vec![error(
            "a witness starts with a `#@witness <id>` header, before any code",
        )];
    }
    parse(text).problems.into_iter().map(error).collect()
}

/// Shape diagnostics for a ledger document. `kind` is `decision`, `rfc`, `case` (the text of
/// `case.toml`) or `witness`.
pub fn lint(kind: &str, text: &str) -> Result<Vec<LintIssue>, String> {
    match kind {
        "decision" => Ok(lint_decision(text)),
        "rfc" => Ok(lint_rfc(text)),
        "case" => Ok(lint_case(text)),
        "witness" => Ok(lint_witness(text)),
        other => Err(format!(
            "unknown kind `{other}`: expected decision, rfc, case or witness"
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_a_full_header() {
        let w = parse(
            "#@witness 0037\n#@expect rejects t057 S025\n#@pending RFC-0042\n#@emits-not \"a \\\"b\\\"\"\ntype Fab <- fab;\n#@expect compiles\n",
        );
        assert_eq!(w.id.as_deref(), Some("0037"));
        assert_eq!(w.expect, Some(Expect::Rejects(vec!["T057".into(), "S025".into()])));
        assert_eq!(w.pending.as_deref(), Some("RFC-0042"));
        assert_eq!(w.emits_not, vec!["a \"b\""]);
        // emits with rejects is contradictory; the later `#@expect` is code, not header.
        assert_eq!(w.problems.len(), 1, "{:?}", w.problems);
    }

    #[test]
    fn malformed_headers_say_why() {
        let problems = |src: &str| parse(src).problems.join("\n");
        assert!(problems("let x <- 1;").contains("missing `#@witness"));
        assert!(problems("#@witness 1\nlet x <- 1;").contains("missing `#@expect`"));
        assert!(problems("#@witness 1\n#@expect rejects T999").contains("unknown diagnostic code `T999`"));
        assert!(problems("#@witness 1\n#@expect rejects").contains("at least one"));
        assert!(problems("#@witness 1\n#@expect compiles\n#@stdout-contains \"x\"").contains("only go with"));
        assert!(problems("#@witness 1\n#@expect compiles\n#@expect runs").contains("more than once"));
        assert!(problems("#@witness 1\n#@expect compiles\n#@bogus").contains("unknown directive"));
        assert!(problems("#@witness 1\n#@expect compiles\n#@emits x").contains("quoted"));
    }

    #[test]
    fn verdicts_follow_the_table() {
        let plain = parse("#@witness 1\n#@expect compiles\n");
        let pending = parse("#@witness 1\n#@expect compiles\n#@pending RFC-1\n");
        let bad = parse("#@witness 1\n");
        assert_eq!(Verdict::of(&plain, true), Verdict::Pass);
        assert_eq!(Verdict::of(&plain, false), Verdict::Fail);
        assert_eq!(Verdict::of(&pending, false), Verdict::Pending);
        assert_eq!(Verdict::of(&pending, true), Verdict::Ready);
        assert_eq!(Verdict::of(&bad, true), Verdict::Malformed);
        assert!(Verdict::Fail.fails_ci() && Verdict::Malformed.fails_ci());
        assert!(!Verdict::Pending.fails_ci() && !Verdict::Ready.fails_ci());
    }

    #[test]
    fn the_rfc_witnesses_of_decision_0037_hold() {
        for src in [
            "#@witness 0037\n#@expect rejects T057\ntype Fab <- fab;\n",
            "#@witness 0037\n#@expect compiles\nlet x: integer <- 3;\n",
            "#@witness 0037\n#@expect rejects S025\nlet x: int foo <- 3;\n",
        ] {
            let r = check_witness(src, &[]);
            assert!(r.agrees, "{src}\n{:?} {:?}", r.observed, r.reasons);
            assert_eq!(r.verdict, Some(Verdict::Pass));
        }
    }

    #[test]
    fn a_wrong_verdict_fails_and_a_pending_one_waits() {
        let r = check_witness("#@witness 1\n#@expect compiles\nlet x: int <- \"a\";\n", &[]);
        assert!(!r.agrees);
        assert_eq!(r.verdict, Some(Verdict::Fail));
        assert!(r.reasons[0].contains("T001"), "{:?}", r.reasons);

        let r = check_witness(
            "#@witness 1\n#@expect compiles\n#@pending RFC-9\nlet x: int <- \"a\";\n",
            &[],
        );
        assert_eq!(r.verdict, Some(Verdict::Pending));
    }

    #[test]
    fn contracts_are_in_scope() {
        let contract = "type Meters <- num & (>= 0);".to_string();
        let r = check_witness(
            "#@witness 0003\n#@expect rejects T001\nlet d: Meters <- -1.5;\n",
            std::slice::from_ref(&contract),
        );
        assert!(r.agrees, "{:?} {:?}", r.observed, r.reasons);
        let r = check_witness(
            "#@witness 0003\n#@expect compiles\nlet d: Meters <- 1.5;\n",
            &[contract],
        );
        assert!(r.agrees, "{:?} {:?}", r.observed, r.reasons);
    }

    #[test]
    fn emits_rules_read_the_generated_r() {
        let r = check_witness(
            "#@witness 1\n#@expect compiles\n#@emits \"42L\"\n#@emits-not \"UseMethod\"\nlet x: int <- 42;\n",
            &[],
        );
        assert!(r.agrees, "{:?} {:?}", r.observed, r.reasons);
    }

    #[test]
    fn runs_is_unsupported_in_mcp() {
        let r = check_witness("#@witness 1\n#@expect runs\n#@stdout-contains \"1\"\nprint(1);\n", &[]);
        assert!(r.unsupported_in_mcp);
        assert!(!r.agrees);
    }

    #[test]
    fn lint_decision_catches_the_ledger_rules() {
        let text = "+++\ntitle = \"T\"\nstatus = \"accepted\"\ndate = \"2026-12-03\"\nproposed_by = \"agent\"\norigin = [\"RFC-0042\", \"nope\"]\n+++\n## Context\n\n## Decision\n\n<!-- x -->\n";
        let issues = lint("decision", text).unwrap();
        let errors: Vec<&str> = issues
            .iter()
            .filter(|i| i.severity == "error")
            .map(|i| i.message.as_str())
            .collect();
        let all = errors.join("\n");
        for expected in [
            "`## Decision` section is empty",
            "`validated_by` is empty",
            "origin `nope`",
            "User impact",
        ] {
            assert!(all.contains(expected), "missing `{expected}` in:\n{all}");
        }
    }

    #[test]
    fn lint_witness_and_case_and_rfc() {
        assert!(lint("witness", "let x <- 1;").unwrap()[0].message.contains("header"));
        assert!(lint("witness", "#@witness 1\n#@expect compiles\nlet x <- 1;")
            .unwrap()
            .is_empty());
        let case = lint("case", "title = \"x\"\nstatus = \"broken\"\n").unwrap();
        assert!(case.iter().any(|i| i.message.contains("unknown status")));
        assert!(case.iter().any(|i| i.message.contains("tags")));
        let rfc = lint(
            "rfc",
            "# T\n```typr\n#@witness RFC-1\n#@expect compiles\nlet x <- 1;\n```\n",
        )
        .unwrap();
        assert!(rfc.iter().any(|i| i.message.contains("Status")));
        assert!(rfc.iter().any(|i| i.message.contains("#@pending")));
        assert!(lint("nope", "").is_err());
    }
}
