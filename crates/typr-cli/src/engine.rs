//! Build engine utilities for TypR CLI
//!
//! Provides functions for:
//! - Parsing code files
//! - Compiling with error collection
//! - Writing standard library files

#![allow(dead_code)]

use crate::io::{get_os_file, read_file};
use crate::metaprogramming::metaprogrammation;
use crate::metaprogramming::metaprogrammation_with_info;
use crate::metaprogramming::ExpansionInfo;
use nom_locate::LocatedSpan;
use std::fs::File;
use std::io::Write;
use std::path::Path;
use typr_core::components::context::config::Environment;
use typr_core::components::context::Context;
use typr_core::components::error_message::syntax_error::SyntaxError;
use typr_core::components::error_message::typr_error::TypRError;
use typr_core::components::language::Lang;
use typr_core::components::r#type::Type;
use typr_core::processes::parsing::{parse, ParseResult};
use typr_core::typing_with_errors;

pub fn write_std_for_type_checking(output_dir: &Path) {
    let rstd = include_str!("../configs/std/std_R.ty");
    let std_path = output_dir.join("std.ty");
    let mut rstd_file = File::create(std_path).unwrap();
    rstd_file.write_all(rstd.as_bytes()).unwrap();
}

pub struct TypRFile<'a> {
    content: &'a str,
    name: String,
}

impl<'a> TypRFile<'a> {
    pub fn new(content: &'a str, name: String) -> TypRFile<'a> {
        TypRFile { content, name }
    }

    /// Parse and return the full ParseResult with AST and collected errors
    pub fn parse_with_errors(self) -> ParseResult {
        parse(LocatedSpan::new_extra(self.content, self.name))
    }

    /// Parse and return just the AST (legacy behavior)
    pub fn parse(self) -> Lang {
        self.parse_with_errors().ast
    }
}

/// The content of the source file at `path`, or a clean error and exit code 1 when it cannot
/// be read. A missing `TypR/main.ty` gets its own message: it is the entry point of a project,
/// and `spec/` (contract files) cannot stand in for it.
fn read_source(path: &Path) -> String {
    if let Some(content) = read_file(path) {
        return content;
    }
    let text = path.to_string_lossy().replace('\\', "/");
    if text == "TypR/main.ty" || text.ends_with("/TypR/main.ty") {
        eprintln!(
            "error: no TypR/main.ty: a TypR project starts from it.\n\
             The code goes in TypR/; spec/ holds contract files (types, `@name: type;` \
             signatures and `Test {{}}` blocks), checked against TypR/ but never compiled."
        );
    } else {
        eprintln!("error: cannot read {}", path.display());
    }
    std::process::exit(1);
}

/// Parse one file without expanding its `mod` imports: a contract file, whose imports are
/// reported (`T067`) rather than resolved in `TypR/`.
pub fn parse_code_unexpanded(path: &Path) -> (Lang, Vec<SyntaxError>) {
    let file = get_os_file(path.to_str().unwrap());
    let file_content = read_source(path);
    let parse_result = TypRFile::new(&file_content, file).parse_with_errors();
    (parse_result.ast, parse_result.errors)
}

/// Parse code and return the AST, plus every syntax error collected while
/// parsing the entry file and every module file it (transitively) imports.
/// Previously these were silently discarded — see `wrong_comment` in
/// `typr-core`'s `parsing/mod.rs` for the underlying `push_parse_error`
/// mechanism this now actually surfaces.
pub fn parse_code(path: &Path, environment: Environment) -> (Lang, Vec<SyntaxError>) {
    let file = get_os_file(path.to_str().unwrap());
    let file_content = read_source(path);
    let base_file = TypRFile::new(&file_content, file);

    let parse_result = base_file.parse_with_errors();
    let mut errors = parse_result.errors;
    let (lang, module_errors) = metaprogrammation(parse_result.ast, environment);
    errors.extend(module_errors);
    (lang, errors)
}

/// Parse code, also returning the set of `.ty` files read (entry file
/// included) with content hashes and module dependency edges — used by the
/// incremental-build manifest. Syntax errors from the entry file and every
/// imported module are folded into `ExpansionInfo::syntax_errors`.
pub fn parse_code_with_info(path: &Path, environment: Environment) -> (Lang, ExpansionInfo) {
    let file = get_os_file(path.to_str().unwrap());
    let file_content = read_source(path);
    let base_file = TypRFile::new(&file_content, file);

    let parse_result = base_file.parse_with_errors();
    let (lang, mut info) = metaprogrammation_with_info(parse_result.ast, environment);
    info.files.insert(
        path.to_string_lossy().into_owned(),
        crate::cache::hash_str(&file_content),
    );
    let mut errors = parse_result.errors;
    errors.append(&mut info.syntax_errors);
    info.syntax_errors = errors;
    (lang, info)
}

/// Parse code from a string (content already loaded, e.g. after shebang stripping)
pub fn parse_code_from_str(content: &str, file_name: &str, environment: Environment) -> (Lang, Vec<SyntaxError>) {
    let base_file = TypRFile::new(content, file_name.to_string());
    let parse_result = base_file.parse_with_errors();
    let mut errors = parse_result.errors;
    let (lang, module_errors) = metaprogrammation(parse_result.ast, environment);
    errors.extend(module_errors);
    (lang, errors)
}

/// Complete result of compiling a TypR file (parsing + type checking)
pub struct CompileResult {
    /// The parsed and type-checked AST
    pub ast: Lang,
    /// The inferred type of the program
    pub inferred_type: Type,
    /// The final typing context
    pub context: Context,
    /// All errors (syntax + type) collected during compilation
    pub errors: Vec<TypRError>,
}

impl CompileResult {
    /// Check if compilation produced any errors
    pub fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }

    /// Get only type errors
    pub fn type_errors(&self) -> Vec<&typr_core::components::error_message::type_error::TypeError> {
        self.errors
            .iter()
            .filter_map(|e| match e {
                TypRError::Type(t) => Some(t),
                _ => None,
            })
            .collect()
    }
}

/// Compile code from a string (useful for REPL and testing)
pub fn compile_string_with_errors(code: &str, file_name: &str, environment: Environment) -> CompileResult {
    let base_file = TypRFile::new(code, file_name.to_string());

    // Parse with error collection
    let parse_result = base_file.parse_with_errors();
    let (ast, module_errors) = metaprogrammation(parse_result.ast, environment);

    // Convert syntax errors (entry file + every imported module) to TypRErrors
    let mut all_errors: Vec<TypRError> = parse_result
        .errors
        .into_iter()
        .chain(module_errors)
        .map(TypRError::Syntax)
        .collect();

    // Type check with error collection
    let context = Context::default();
    let typing_result = typing_with_errors(&context, &ast);

    // Collect type errors
    all_errors.extend(typing_result.errors);

    CompileResult {
        ast: typing_result.type_context.lang,
        inferred_type: typing_result.type_context.value,
        context: typing_result.type_context.context,
        errors: all_errors,
    }
}
