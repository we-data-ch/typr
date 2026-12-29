use crate::components::error_message::help_message::ErrorMsg;
use crate::components::error_message::syntax_error::SyntaxError;
use crate::components::error_message::type_error::TypeError;
use crate::components::language::operators::as_written;
use std::fmt;

/// Enum unifie pour toutes les erreurs TypR
/// Permet de collecter les erreurs de type et de syntaxe ensemble
#[derive(Debug, Clone)]
#[allow(clippy::large_enum_variant)]
pub enum TypRError {
    Type(TypeError),
    Syntax(SyntaxError),
}

/// Every diagnostic code the compiler declares: `SyntaxError::code`, `TypeError::code`, and the
/// `#! gen` annotation warnings (`T058`-`T062`). Witnesses (rfcs/0037-project-ledger.md) name
/// codes in their `#@expect` header and are reported as malformed when a code is not in this
/// list, which catches typos and renumbered codes. `tests::codes_match_the_code_functions`
/// keeps it in step with the `code()` functions.
pub const CODES: &[&str] = &[
    "S001", "S002", "S003", "S004", "S005", "S006", "S007", "S008", "S009", "S010", "S011", "S012", "S013", "S014",
    "S015", "S016", "S017", "S018", "S019", "S020", "S021", "S022", "S023", "S024", "S025", "S026", "S027", "S028",
    "T001", "T002", "T003", "T004", "T005", "T006", "T007", "T008", "T009", "T010", "T011", "T012", "T013", "T014",
    "T015", "T016", "T017", "T018", "T019", "T020", "T021", "T022", "T023", "T024", "T025", "T026", "T027", "T028",
    "T029", "T030", "T031", "T032", "T033", "T034", "T035", "T036", "T037", "T038", "T039", "T040", "T041", "T042",
    "T043", "T044", "T045", "T046", "T047", "T048", "T049", "T050", "T051", "T052", "T053", "T054", "T055", "T056",
    "T057", "T058", "T059", "T060", "T061", "T062", "T063", "T064", "T065", "T066", "T067", "T068", "T069", "T070",
    "T071", "T072", "T073", "T074", "T075", "T076", "T077", "T078", "T079", "T080", "T081", "T082", "T083", "T084",
    "T085", "T086", "T087",
];

/// Whether `code` is one the compiler declares (case-insensitive).
pub fn is_known_code(code: &str) -> bool {
    CODES.iter().any(|c| c.eq_ignore_ascii_case(code))
}

impl TypRError {
    pub fn type_error(err: TypeError) -> Self {
        TypRError::Type(err)
    }

    pub fn syntax_error(err: SyntaxError) -> Self {
        TypRError::Syntax(err)
    }

    pub fn display(self) -> String {
        match self {
            TypRError::Type(te) => te.display(),
            TypRError::Syntax(se) => se.display(),
        }
    }

    /// Get the HelpData containing position information for this error.
    /// Returns the primary error location (first position in case of double-location errors).
    pub fn get_help_data(&self) -> Option<crate::components::error_message::help_data::HelpData> {
        match self {
            TypRError::Type(te) => te.get_help_data(),
            TypRError::Syntax(se) => se.get_help_data(),
        }
    }

    /// Get a simple error message without file access (for LSP use).
    pub fn simple_message(&self) -> String {
        as_written(&match self {
            TypRError::Type(te) => te.simple_message(),
            TypRError::Syntax(se) => se.simple_message(),
        })
    }

    /// Stable identifier for this error's variant (`T0xx` for type errors,
    /// `S0xx` for syntax errors) — see `TypeError::code`/`SyntaxError::code`.
    pub fn code(&self) -> &'static str {
        match self {
            TypRError::Type(te) => te.code(),
            TypRError::Syntax(se) => se.code(),
        }
    }
}

impl ErrorMsg for TypRError {
    fn display(self) -> String {
        match self {
            TypRError::Type(err) => err.display(),
            TypRError::Syntax(err) => err.display(),
        }
    }
}

impl fmt::Display for TypRError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TypRError::Type(err) => write!(f, "{}", err.clone().display()),
            TypRError::Syntax(err) => write!(f, "{}", err.clone().display()),
        }
    }
}

impl From<TypeError> for TypRError {
    fn from(err: TypeError) -> Self {
        TypRError::Type(err)
    }
}

impl From<SyntaxError> for TypRError {
    fn from(err: SyntaxError) -> Self {
        TypRError::Syntax(err)
    }
}

/// Structure pour collecter plusieurs erreurs
#[derive(Debug, Clone, Default)]
pub struct ErrorCollector {
    errors: Vec<TypRError>,
}

impl ErrorCollector {
    pub fn new() -> Self {
        ErrorCollector { errors: Vec::new() }
    }

    pub fn push(&mut self, error: TypRError) {
        self.errors.push(error);
    }

    pub fn push_type_error(&mut self, error: TypeError) {
        self.errors.push(TypRError::Type(error));
    }

    pub fn push_syntax_error(&mut self, error: SyntaxError) {
        self.errors.push(TypRError::Syntax(error));
    }

    pub fn extend(&mut self, other: ErrorCollector) {
        self.errors.extend(other.errors);
    }

    pub fn extend_vec(&mut self, errors: Vec<TypRError>) {
        self.errors.extend(errors);
    }

    pub fn is_empty(&self) -> bool {
        self.errors.is_empty()
    }

    pub fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }

    pub fn len(&self) -> usize {
        self.errors.len()
    }

    pub fn get_errors(&self) -> &Vec<TypRError> {
        &self.errors
    }

    pub fn into_errors(self) -> Vec<TypRError> {
        self.errors
    }

    /// Affiche toutes les erreurs collectees
    pub fn display_all(&self) -> String {
        self.errors
            .iter()
            .enumerate()
            .map(|(i, err)| format!("Error {}: {}", i + 1, err))
            .collect::<Vec<_>>()
            .join("\n\n")
    }
}

impl From<Vec<TypRError>> for ErrorCollector {
    fn from(errors: Vec<TypRError>) -> Self {
        ErrorCollector { errors }
    }
}

impl From<TypRError> for ErrorCollector {
    fn from(error: TypRError) -> Self {
        ErrorCollector { errors: vec![error] }
    }
}

#[cfg(test)]
mod codes_tests {
    use super::CODES;

    /// The codes written as `=> "X000"` in the `code()` functions of the three sources.
    fn declared(source: &str) -> Vec<String> {
        source
            .split("=> \"")
            .skip(1)
            .filter_map(|rest| rest.get(..4))
            .filter(|c| {
                let b = c.as_bytes();
                (b[0] == b'S' || b[0] == b'T') && b[1..].iter().all(u8::is_ascii_digit)
            })
            .map(str::to_string)
            .collect()
    }

    #[test]
    fn codes_match_the_code_functions() {
        let mut found: Vec<String> = [
            include_str!("syntax_error.rs"),
            include_str!("type_error.rs"),
            include_str!("../../processes/schema/gen_annotations.rs"),
        ]
        .iter()
        .flat_map(|s| declared(s))
        .collect();
        found.sort();
        found.dedup();
        let listed: Vec<String> = CODES.iter().map(|c| c.to_string()).collect();
        assert_eq!(found, listed, "update typr_error::CODES");
    }
}
