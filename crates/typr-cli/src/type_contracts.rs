//! `typr build --contracts`: one self-contained R file holding the constructors,
//! validators, coercers and `.typr_registry` of a project's types, and only the
//! `std.R` helpers they call (rfcs/0000-project-type-contracts.md).
//!
//! It is what an ordinary R project (no `DESCRIPTION`) sources to use the types
//! of its `TypR/main.ty`: no standard library, no `UseMethod` stubs, nothing
//! that masks base R. Not to be confused with `crate::contracts`, the
//! `spec/*.spec.ty` conformance contracts of the project ledger.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Component, Path, PathBuf};

use typr_core::components::context::Context;
use typr_core::components::language::Lang;
use typr_core::processes::transpiling::translatable::RTranslatable;

/// Where the contracts file goes when `typr.toml` does not say.
pub const DEFAULT_OUTPUT: &str = "R/typr_types.R";

const STD_R: &str = include_str!("../configs/src/std.R");

/// The contracts file of the project at `root`, or `None` for a package build.
///
/// Contracts mode is on when `forced` (`--contracts`) or when the project has no
/// `DESCRIPTION`: a project that is not an R package has nothing to do with
/// `std.R`, `NAMESPACE` or `devtools`. The path is `[contracts] output` in
/// `typr.toml`, relative to the project root, or [`DEFAULT_OUTPUT`].
pub fn output_path(root: &Path, forced: bool) -> Result<Option<PathBuf>, String> {
    if !forced && root.join("DESCRIPTION").is_file() {
        return Ok(None);
    }
    let configured = fs::read_to_string(root.join(crate::type_registry::PROJECT_CONFIG_NAME))
        .ok()
        .and_then(|src| src.parse::<toml::Value>().ok())
        .and_then(|v| v.get("contracts")?.get("output").cloned());
    let path = match configured {
        None => PathBuf::from(DEFAULT_OUTPUT),
        Some(toml::Value::String(s)) => PathBuf::from(s),
        Some(_) => return Err("typr.toml [contracts] output must be a string".to_string()),
    };
    let inside = path
        .components()
        .all(|c| matches!(c, Component::Normal(_) | Component::CurDir));
    if !inside || path.extension().and_then(|e| e.to_str()) != Some("R") {
        return Err(format!(
            "typr.toml [contracts] output must be a relative path to a `.R` file inside the project, got `{}`",
            path.display()
        ));
    }
    Ok(Some(path))
}

/// The top-level type declarations of a type-checked program.
fn type_declarations(code: &[Lang]) -> Vec<&Lang> {
    let mut out = Vec::new();
    for item in code {
        match item {
            Lang::Alias { .. } => out.push(item),
            Lang::Lines { value, .. } => out.extend(type_declarations(value)),
            _ => {}
        }
    }
    out
}

/// The R of every type declaration in `code`, and nothing else.
pub fn transpile_types(code: &[Lang], context: &Context) -> String {
    typr_core::processes::transpiling::reset_include_stack();
    typr_core::processes::transpiling::reset_import_from_stack();
    type_declarations(code)
        .into_iter()
        .map(|lang| lang.to_r(context).0)
        .filter(|r| !r.trim().is_empty())
        .collect::<Vec<_>>()
        .join("\n\n")
}

/// One top-level definition of `std.R`: its name and its source.
struct Chunk {
    name: String,
    text: String,
}

/// The name a top-level `std.R` line defines, if it starts a definition.
fn defined_name(line: &str) -> Option<String> {
    let (lhs, _) = line.split_once(" <- ")?;
    let name = if let Some(quoted) = lhs.strip_prefix('`') {
        quoted.strip_suffix('`')?
    } else {
        lhs
    };
    let syntactic = name
        .chars()
        .all(|c| c.is_alphanumeric() || c == '.' || c == '_' || c == '%' || c == '[' || c == '=');
    (!name.is_empty() && syntactic && !line.starts_with(char::is_whitespace)).then(|| name.to_string())
}

/// `std.R` cut into its top-level definitions. Comments and blank lines between
/// two definitions stay with the previous one, so they are dropped with it.
fn chunks(std: &str) -> Vec<Chunk> {
    let mut out: Vec<Chunk> = Vec::new();
    for line in std.lines() {
        match defined_name(line) {
            Some(name) => out.push(Chunk {
                name,
                text: format!("{line}\n"),
            }),
            None => {
                if let Some(last) = out.last_mut() {
                    last.text.push_str(line);
                    last.text.push('\n');
                }
            }
        }
    }
    for chunk in &mut out {
        // Trailing comments introduce the *next* definition: keep only code.
        let mut lines: Vec<&str> = chunk.text.lines().collect();
        while lines
            .last()
            .is_some_and(|l| l.trim().is_empty() || l.trim_start().starts_with('#'))
        {
            lines.pop();
        }
        chunk.text = format!("{}\n", lines.join("\n"));
    }
    out
}

/// The R identifiers `code` mentions outside string literals and comments.
fn identifiers(code: &str) -> BTreeSet<String> {
    let mut out = BTreeSet::new();
    let mut current = String::new();
    let mut chars = code.chars().peekable();
    let flush = |current: &mut String, out: &mut BTreeSet<String>| {
        if current.starts_with(|c: char| c.is_alphabetic() || c == '.') {
            out.insert(std::mem::take(current));
        } else {
            current.clear();
        }
    };
    while let Some(c) = chars.next() {
        match c {
            '"' | '\'' => {
                flush(&mut current, &mut out);
                while let Some(d) = chars.next() {
                    if d == '\\' {
                        chars.next();
                    } else if d == c {
                        break;
                    }
                }
            }
            '#' => {
                flush(&mut current, &mut out);
                for d in chars.by_ref() {
                    if d == '\n' {
                        break;
                    }
                }
            }
            '`' => {
                flush(&mut current, &mut out);
                let mut quoted = String::new();
                for d in chars.by_ref() {
                    if d == '`' {
                        break;
                    }
                    quoted.push(d);
                }
                out.insert(quoted);
            }
            c if c.is_alphanumeric() || c == '.' || c == '_' => current.push(c),
            _ => flush(&mut current, &mut out),
        }
    }
    flush(&mut current, &mut out);
    out
}

/// The `std.R` definitions `code` needs, transitively, in `std.R` order.
///
/// A name that base R (or stats, utils, methods) already defines is never
/// pulled in, so the file cannot mask it: `anyNA`, `append` or `max` in a
/// contract are base R's. A generic that is pulled in brings its methods.
fn helpers_for(code: &str, std: &str, is_base_name: &dyn Fn(&str) -> bool) -> String {
    let all = chunks(std);
    let mut by_name: BTreeMap<&str, Vec<usize>> = BTreeMap::new();
    for (i, chunk) in all.iter().enumerate() {
        by_name.entry(chunk.name.as_str()).or_default().push(i);
    }
    let mut wanted: BTreeSet<usize> = BTreeSet::new();
    let mut seen: BTreeSet<String> = BTreeSet::new();
    let mut queue: Vec<String> = identifiers(code).into_iter().collect();
    while let Some(name) = queue.pop() {
        if !seen.insert(name.clone()) || is_base_name(&name) {
            continue;
        }
        let Some(indices) = by_name.get(name.as_str()) else {
            continue;
        };
        let mut found: Vec<usize> = indices.clone();
        if indices.iter().any(|&i| all[i].text.contains("UseMethod(")) {
            let prefix = format!("{name}.");
            found.extend(
                all.iter()
                    .enumerate()
                    .filter(|(_, c)| c.name.starts_with(&prefix))
                    .map(|(i, _)| i),
            );
        }
        for i in found {
            if wanted.insert(i) {
                queue.extend(identifiers(&all[i].text));
            }
        }
    }
    wanted
        .into_iter()
        .map(|i| all[i].text.as_str())
        .collect::<Vec<_>>()
        .join("\n")
}

/// The whole contracts file: header, helpers, type code, registry.
pub fn render(types_r: &str, registry_r: &str, sources: &[String]) -> String {
    let seed = crate::r_name_cache::RNameCache::seed();
    let is_base_name = |name: &str| seed.lookup(name).is_some();
    // The registry is data: only the type code calls helpers.
    let helpers = helpers_for(types_r, STD_R, &is_base_name);
    let from = if sources.is_empty() {
        "TypR/main.ty".to_string()
    } else {
        sources.join(", ")
    };
    format!(
        "# Generated by typr {version} from {from}. Do not edit by hand.\n\
         # Regenerate with `typr build --contracts` (or typrtools::compile_types()).\n\
         # Self-contained: source() it, or load it with typrtools::load_types().\n\n\
         # ---- Helpers (from the TypR runtime) ----\n{helpers}\n\
         # ---- Types ----\n{types_r}\n\n\
         # ---- Registry ----\n{registry_r}",
        version = env!("CARGO_PKG_VERSION"),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    const STD: &str = "\
typr_fail <- function(type, msg) {
  stop(structure(class = c(\"typr_validation_error\", \"error\", \"condition\"), list(message = msg)))
}

# coercion
typr_coerce_int <- function(x) {
  if (anyNA(x)) typr_fail(\"\", \"na\")
  as.integer(x)
}
max <- function(a, ...) UseMethod(\"max\")
max.default <- function(a, ...) base::max(a, ...)
typr_validate <- function(x, ...) UseMethod(\"typr_validate\")
typr_validate.default <- function(x, ...) x
unused <- function() typr_fail(\"a\", \"b\")
";

    fn base(name: &str) -> bool {
        matches!(
            name,
            "max" | "anyNA" | "stop" | "structure" | "c" | "list" | "as.integer"
        )
    }

    #[test]
    fn pulls_helpers_transitively_and_in_order() {
        let out = helpers_for("x <- typr_coerce_int(y)", STD, &base);
        assert!(out.contains("typr_coerce_int <- function"), "{out}");
        assert!(out.contains("typr_fail <- function"), "{out}");
        assert!(out.find("typr_fail").unwrap() < out.find("typr_coerce_int").unwrap());
        assert!(!out.contains("unused"), "{out}");
        assert!(!out.contains("# coercion"), "{out}");
    }

    #[test]
    fn never_pulls_a_base_name() {
        let out = helpers_for("max(1, 2)", STD, &base);
        assert!(out.is_empty(), "{out}");
    }

    #[test]
    fn a_generic_brings_its_methods() {
        let out = helpers_for("x <- typr_validate(x)", STD, &base);
        assert!(out.contains("typr_validate.default"), "{out}");
    }

    #[test]
    fn names_in_strings_and_comments_are_not_references() {
        let out = helpers_for("msg <- \"typr_fail\" # typr_coerce_int\n", STD, &base);
        assert!(out.is_empty(), "{out}");
    }

    #[test]
    fn output_path_follows_description_and_typr_toml() {
        let dir = std::env::temp_dir().join(format!("typr_contracts_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        assert_eq!(output_path(&dir, false).unwrap(), Some(PathBuf::from(DEFAULT_OUTPUT)));
        fs::write(dir.join("DESCRIPTION"), "Package: x\n").unwrap();
        assert_eq!(output_path(&dir, false).unwrap(), None);
        assert_eq!(output_path(&dir, true).unwrap(), Some(PathBuf::from(DEFAULT_OUTPUT)));
        fs::write(dir.join("typr.toml"), "[contracts]\noutput = \"lib/types.R\"\n").unwrap();
        assert_eq!(output_path(&dir, true).unwrap(), Some(PathBuf::from("lib/types.R")));
        fs::write(dir.join("typr.toml"), "[contracts]\noutput = \"../out.R\"\n").unwrap();
        assert!(output_path(&dir, true).is_err());
        let _ = fs::remove_dir_all(&dir);
    }
}
