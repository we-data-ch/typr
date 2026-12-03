//! Checks of the `#! gen` annotations above type declarations.
//!
//! The annotations are metadata (decision 0041): nothing here influences typing
//! or produces code, and every finding is a warning. The generation itself
//! happens outside the compiler, on the exported schema.
//!
//! ```text
//! qte: poisson(lambda = 3)                 a law for a column
//! remise: na = 0.05                        a proportion of missing values
//! prix ~ produit: lognormal(meanlog = [1, 2])   one law per category
//! total ~ 2.5 * qte + normal(0, 1)         a formula over other columns
//! corr(prix, qte) = -0.4                   a correlation
//! ```

use super::{export_with_annotations, Literal, Node, Schema};
use crate::components::context::Context;
use crate::components::error_message::help_data::HelpData;
use crate::components::language::Lang;
use miette::{LabeledSpan, MietteDiagnostic, NamedSource, Report, Severity};

/// What is wrong with an annotation; one stable code each.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WarningKind {
    /// The line cannot be read, or repeats an earlier one.
    Unreadable,
    UnknownColumn,
    /// Unknown law or parameter, or a value the parameter does not accept.
    BadLaw,
    /// The law contradicts the column's type or refinement.
    DomainConflict,
    /// A relation between columns that are not of the kind it needs.
    BadRelation,
}

#[derive(Debug, Clone)]
pub struct AnnotationWarning {
    pub kind: WarningKind,
    message: String,
    /// The `#!` line.
    pub site: HelpData,
}

impl AnnotationWarning {
    /// In the `T0xx` namespace of `TypeError::code`, which never reuses these.
    pub fn code(&self) -> &'static str {
        match self.kind {
            WarningKind::Unreadable => "T058",
            WarningKind::UnknownColumn => "T059",
            WarningKind::BadLaw => "T060",
            WarningKind::DomainConflict => "T061",
            WarningKind::BadRelation => "T062",
        }
    }

    pub fn simple_message(&self) -> String {
        self.message.clone()
    }

    /// The report with the source line, as for errors.
    pub fn display(&self) -> String {
        let start = self.site.get_offset();
        let mut diagnostic = MietteDiagnostic::new(self.message.clone())
            .with_code(self.code())
            .with_severity(Severity::Warning);
        let Some((file, source)) = self.site.get_file_data() else {
            return format!("{:?}", Report::new(diagnostic));
        };
        diagnostic = diagnostic.with_label(LabeledSpan::at(start..self.site.get_end(), "in this annotation"));
        format!(
            "{:?}",
            Report::new(diagnostic).with_source_code(NamedSource::new(file, source))
        )
    }
}

/// The warnings of every `#! gen` line of `program`, `context` being the one its
/// type checking returned. Meant for a program without type errors.
pub fn check_annotations(context: &Context, program: &Lang) -> Vec<AnnotationWarning> {
    if !has_annotated_declaration(program) {
        return Vec::new();
    }
    let (schema, declarations) = export_with_annotations(context, program);
    let mut warnings = Vec::new();
    for (key, lines) in declarations {
        let Some((_, declaration)) = schema.types.0.iter().find(|(k, _)| *k == key) else {
            continue;
        };
        let mut checker = Checker {
            schema: &schema,
            type_name: &key,
            fields: declaration.node.fields.as_ref().map(|f| f.0.as_slice()),
            laws: Vec::new(),
            na: Vec::new(),
        };
        for line in lines.iter().filter(|l| l.key == "gen") {
            if let Err((kind, message)) = checker.line(&line.value) {
                warnings.push(AnnotationWarning {
                    kind,
                    message,
                    site: line.site.clone(),
                });
            }
        }
    }
    warnings
}

/// Spares the export to the programs without any annotation.
fn has_annotated_declaration(lang: &Lang) -> bool {
    match lang {
        Lang::Lines { value, .. } => value.iter().any(has_annotated_declaration),
        Lang::Module { body, .. } => body.iter().any(has_annotated_declaration),
        Lang::Alias { help_data, .. } => super::annotation_lines(help_data).iter().any(|l| l.key == "gen"),
        _ => false,
    }
}

// --- Syntax ----------------------------------------------------------------

#[derive(Debug, Clone, PartialEq)]
enum Token {
    Ident(String),
    Number(f64),
    Symbol(char),
}

fn tokenize(text: &str) -> Vec<Token> {
    let chars: Vec<char> = text.chars().collect();
    let mut tokens = Vec::new();
    let mut i = 0;
    let digit_at = |i: usize| chars.get(i).is_some_and(char::is_ascii_digit);
    while i < chars.len() {
        let c = chars[i];
        let start = i;
        if c.is_whitespace() {
            i += 1;
        } else if c.is_alphabetic() || c == '_' {
            while chars.get(i).is_some_and(|c| c.is_alphanumeric() || *c == '_') {
                i += 1;
            }
            tokens.push(Token::Ident(chars[start..i].iter().collect()));
        } else if digit_at(i) || (c == '.' && digit_at(i + 1)) {
            while digit_at(i) || chars.get(i) == Some(&'.') {
                i += 1;
            }
            if matches!(chars.get(i), Some('e' | 'E')) {
                let sign = usize::from(matches!(chars.get(i + 1), Some('+' | '-')));
                if digit_at(i + 1 + sign) {
                    i += 1 + sign;
                    while digit_at(i) {
                        i += 1;
                    }
                }
            }
            let word: String = chars[start..i].iter().collect();
            // `1.2.3` is not a number: keep a symbol nothing accepts.
            tokens.push(word.parse().map_or(Token::Symbol('?'), Token::Number));
        } else {
            tokens.push(Token::Symbol(c));
            i += 1;
        }
    }
    tokens
}

#[derive(Debug, Clone, PartialEq)]
enum Value {
    Number(f64),
    List(Vec<f64>),
}

#[derive(Debug, Clone, PartialEq)]
struct Call {
    name: String,
    args: Vec<(Option<String>, Value)>,
}

#[derive(Debug, Clone, PartialEq)]
enum Spec {
    Na(f64),
    Law(Call),
}

#[derive(Debug, Clone, PartialEq)]
enum Annotation {
    Column {
        target: String,
        parent: Option<String>,
        spec: Spec,
    },
    Formula {
        target: String,
        columns: Vec<String>,
        calls: Vec<Call>,
    },
    Correlation {
        left: String,
        right: String,
        value: f64,
    },
}

struct Parser {
    tokens: Vec<Token>,
    at: usize,
    /// Columns and law calls met in a formula.
    columns: Vec<String>,
    calls: Vec<Call>,
}

type Parsed<T> = Result<T, String>;

impl Parser {
    fn peek(&self) -> Option<&Token> {
        self.tokens.get(self.at)
    }

    fn next(&mut self) -> Option<Token> {
        let token = self.tokens.get(self.at).cloned();
        self.at += 1;
        token
    }

    fn eat(&mut self, symbol: char) -> bool {
        let found = self.peek() == Some(&Token::Symbol(symbol));
        self.at += usize::from(found);
        found
    }

    fn expect(&mut self, symbol: char) -> Parsed<()> {
        if self.eat(symbol) {
            Ok(())
        } else {
            Err(format!("expected `{symbol}`"))
        }
    }

    fn ident(&mut self) -> Parsed<String> {
        match self.next() {
            Some(Token::Ident(name)) => Ok(name),
            _ => Err("expected a name".to_string()),
        }
    }

    fn number(&mut self) -> Parsed<f64> {
        let sign = if self.eat('-') { -1.0 } else { 1.0 };
        match self.next() {
            Some(Token::Number(n)) => Ok(sign * n),
            _ => Err("expected a number".to_string()),
        }
    }

    fn end(&self) -> Parsed<()> {
        if self.at < self.tokens.len() {
            Err("unexpected text at the end".to_string())
        } else {
            Ok(())
        }
    }

    fn annotation(&mut self) -> Parsed<Annotation> {
        let target = self.ident()?;
        if target == "corr" && self.eat('(') {
            let left = self.ident()?;
            self.expect(',')?;
            let right = self.ident()?;
            self.expect(')')?;
            self.expect('=')?;
            let value = self.number()?;
            self.end()?;
            return Ok(Annotation::Correlation { left, right, value });
        }
        if self.eat(':') {
            let spec = self.spec()?;
            return Ok(Annotation::Column {
                target,
                parent: None,
                spec,
            });
        }
        if !self.eat('~') {
            return Err("expected `:` or `~` after the column name".to_string());
        }
        if matches!(self.peek(), Some(Token::Ident(_))) && self.tokens.get(self.at + 1) == Some(&Token::Symbol(':')) {
            let parent = self.ident()?;
            self.expect(':')?;
            let spec = self.spec()?;
            return Ok(Annotation::Column {
                target,
                parent: Some(parent),
                spec,
            });
        }
        self.expression(0)?;
        self.end()?;
        Ok(Annotation::Formula {
            target,
            columns: std::mem::take(&mut self.columns),
            calls: std::mem::take(&mut self.calls),
        })
    }

    fn spec(&mut self) -> Parsed<Spec> {
        let name = self.ident()?;
        if name == "na" && self.eat('=') {
            let proportion = self.number()?;
            self.end()?;
            return Ok(Spec::Na(proportion));
        }
        self.expect('(')?;
        // The arguments of `table` have no settled form: only the parentheses count.
        if name == "table" {
            let mut depth = 1;
            while depth > 0 {
                match self.next() {
                    Some(Token::Symbol('(')) => depth += 1,
                    Some(Token::Symbol(')')) => depth -= 1,
                    Some(_) => {}
                    None => return Err("expected `)`".to_string()),
                }
            }
            self.end()?;
            return Ok(Spec::Law(Call { name, args: Vec::new() }));
        }
        let call = self.arguments(name)?;
        self.end()?;
        Ok(Spec::Law(call))
    }

    /// The arguments of a call, its `(` already read.
    fn arguments(&mut self, name: String) -> Parsed<Call> {
        let mut args = Vec::new();
        if self.eat(')') {
            return Ok(Call { name, args });
        }
        loop {
            let key = match (self.peek(), self.tokens.get(self.at + 1)) {
                (Some(Token::Ident(key)), Some(Token::Symbol('='))) => {
                    let key = key.clone();
                    self.at += 2;
                    Some(key)
                }
                _ => None,
            };
            let value = if self.eat('[') {
                let mut list = Vec::new();
                if !self.eat(']') {
                    loop {
                        list.push(self.number()?);
                        if !self.eat(',') {
                            break;
                        }
                    }
                    self.expect(']')?;
                }
                Value::List(list)
            } else {
                Value::Number(self.number()?)
            };
            args.push((key, value));
            if !self.eat(',') {
                break;
            }
        }
        self.expect(')')?;
        Ok(Call { name, args })
    }

    /// `+ - * /` over numbers, columns, law calls and parentheses.
    fn expression(&mut self, depth: usize) -> Parsed<()> {
        if depth > 64 {
            return Err("formula nested too deeply".to_string());
        }
        loop {
            while self.eat('-') {}
            match self.next() {
                Some(Token::Number(_)) => {}
                Some(Token::Ident(name)) => {
                    if self.eat('(') {
                        let call = self.arguments(name)?;
                        self.calls.push(call);
                    } else {
                        self.columns.push(name);
                    }
                }
                Some(Token::Symbol('(')) => {
                    self.expression(depth + 1)?;
                    self.expect(')')?;
                }
                _ => return Err("expected a number, a column or a law".to_string()),
            }
            if !['+', '-', '*', '/'].into_iter().any(|op| self.eat(op)) {
                return Ok(());
            }
        }
    }
}

fn parse(text: &str) -> Parsed<Annotation> {
    Parser {
        tokens: tokenize(text),
        at: 0,
        columns: Vec::new(),
        calls: Vec::new(),
    }
    .annotation()
}

// --- Laws ------------------------------------------------------------------

#[derive(Debug, Clone, Copy, PartialEq)]
enum Law {
    Uniform,
    Normal,
    LogNormal,
    Poisson,
    Binomial,
    Categorical,
    Table,
}

const KNOWN_LAWS: &str = "uniforme, normale, lognormale, poisson, binomiale, categorie, table";

/// What a parameter accepts.
#[derive(Clone, Copy)]
enum Accepts {
    Real,
    Positive,
    NonNegative,
    Count,
    Probability,
    Weights,
}

impl Law {
    fn from_name(name: &str) -> Option<Law> {
        Some(match name {
            "uniforme" | "uniform" => Law::Uniform,
            "normale" | "normal" => Law::Normal,
            "lognormale" | "lognormal" => Law::LogNormal,
            "poisson" => Law::Poisson,
            "binomiale" | "binomial" | "binom" => Law::Binomial,
            "categorie" | "categorielle" | "category" => Law::Categorical,
            "table" => Law::Table,
            _ => return None,
        })
    }

    /// Parameters in positional order.
    fn parameters(self) -> &'static [(&'static str, Accepts)] {
        match self {
            Law::Uniform | Law::Table => &[],
            Law::Normal => &[("mean", Accepts::Real), ("sd", Accepts::Positive)],
            Law::LogNormal => &[("meanlog", Accepts::Real), ("sdlog", Accepts::Positive)],
            Law::Poisson => &[("lambda", Accepts::NonNegative)],
            Law::Binomial => &[("size", Accepts::Count), ("prob", Accepts::Probability)],
            Law::Categorical => &[("poids", Accepts::Weights)],
        }
    }

    fn is_numeric(self) -> bool {
        matches!(self, Law::Normal | Law::LogNormal | Law::Poisson | Law::Binomial)
    }
}

type Finding = (WarningKind, String);

fn bad_law(message: String) -> Finding {
    (WarningKind::BadLaw, message)
}

/// Checks a call's name, parameters and values. `levels` is the number of
/// values of the conditioning column, when the law is conditional and it is
/// known: a parameter may then be a list with one value per level.
/// Returns the law and the largest `size` of a binomial.
fn check_call(call: &Call, conditional: bool, levels: Option<usize>) -> Result<(Law, Option<f64>), Finding> {
    let name = &call.name;
    let Some(law) = Law::from_name(name) else {
        return Err(bad_law(format!("unknown law `{name}` (known: {KNOWN_LAWS})")));
    };
    if law == Law::Table {
        return Ok((law, None));
    }
    let parameters = law.parameters();
    let mut given: Vec<Option<&Value>> = vec![None; parameters.len()];
    let mut positional = Vec::new();
    for (key, value) in &call.args {
        let Some(key) = key else {
            positional.push(value);
            continue;
        };
        let key = match (law, key.as_str()) {
            (Law::Binomial, "p") => "prob",
            (_, key) => key,
        };
        let Some(index) = parameters.iter().position(|(p, _)| *p == key) else {
            let known: Vec<&str> = parameters.iter().map(|(p, _)| *p).collect();
            let known = if known.is_empty() {
                "it takes none".to_string()
            } else {
                format!("known: {}", known.join(", "))
            };
            return Err(bad_law(format!("`{name}` has no parameter `{key}` ({known})")));
        };
        if given[index].replace(value).is_some() {
            return Err(bad_law(format!("parameter `{key}` of `{name}` is given twice")));
        }
    }
    // As in R, unnamed arguments fill the parameters left, in order.
    let mut free = given.iter_mut().filter(|slot| slot.is_none());
    for value in positional {
        let Some(slot) = free.next() else {
            return Err(bad_law(format!("too many arguments for `{name}`")));
        };
        *slot = Some(value);
    }

    let mut size = None;
    for ((parameter, accepts), value) in parameters.iter().zip(given) {
        let Some(value) = value else {
            continue;
        };
        let numbers = match (value, accepts) {
            (Value::List(list), Accepts::Weights) => list.clone(),
            (Value::Number(_), Accepts::Weights) => {
                return Err(bad_law(format!("`{parameter}` of `{name}` takes a list: [5, 3, 1]")))
            }
            (Value::Number(n), _) => vec![*n],
            (Value::List(list), _) if conditional => {
                if list.is_empty() || levels.is_some_and(|k| k != list.len()) {
                    return Err(bad_law(format!(
                        "`{parameter}` of `{name}` lists {} value(s), one per category is expected{}",
                        list.len(),
                        levels.map_or(String::new(), |k| format!(" ({k})"))
                    )));
                }
                list.clone()
            }
            (Value::List(_), _) => {
                return Err(bad_law(format!(
                    "`{parameter}` of `{name}` takes a single number (a list needs `column ~ category`)"
                )))
            }
        };
        let valid = |n: &f64| match accepts {
            Accepts::Real => true,
            Accepts::Positive => *n > 0.0,
            Accepts::NonNegative | Accepts::Weights => *n >= 0.0,
            Accepts::Count => *n >= 0.0 && n.fract() == 0.0,
            Accepts::Probability => (0.0..=1.0).contains(n),
        };
        let expected = match accepts {
            Accepts::Real => "a number",
            Accepts::Positive => "a positive number",
            Accepts::NonNegative => "a number >= 0",
            Accepts::Count => "a whole number >= 0",
            Accepts::Probability => "a probability between 0 and 1",
            Accepts::Weights => "weights >= 0",
        };
        if let Some(n) = numbers.iter().find(|n| !valid(n)) {
            return Err(bad_law(format!(
                "`{parameter}` of `{name}` must be {expected}, got {n}"
            )));
        }
        match accepts {
            Accepts::Weights if numbers.iter().all(|n| *n == 0.0) => {
                return Err(bad_law(format!("`{parameter}` of `{name}` needs a positive weight")))
            }
            Accepts::Count => size = numbers.iter().copied().reduce(f64::max),
            _ => {}
        }
    }
    Ok((law, size))
}

// --- Columns ---------------------------------------------------------------

/// What a column holds, references followed.
struct Column {
    /// `int`, `num`, `char`, `bool`, or the type of anything else.
    type_: &'static str,
    /// Number of permitted literals.
    literals: Option<usize>,
    na: bool,
    /// Bounds on the value: `(limit, open)`.
    lo: Option<(f64, bool)>,
    hi: Option<(f64, bool)>,
}

impl Column {
    fn is_unknown(&self) -> bool {
        matches!(self.type_, "opaque" | "generic")
    }

    fn is_numeric(&self) -> bool {
        matches!(self.type_, "int" | "num") && self.literals.is_none()
    }

    /// Whether a law can be conditioned on this column.
    fn is_category(&self) -> bool {
        self.literals.is_some() || matches!(self.type_, "bool" | "char")
    }

    /// Number of categories, when finite.
    fn levels(&self) -> Option<usize> {
        self.literals.or((self.type_ == "bool").then_some(2))
    }

    fn describe(&self) -> String {
        match self.literals {
            Some(_) => format!("a set of {} literals", self.type_),
            None => format!("of type {}", self.type_),
        }
    }
}

fn column<'a>(schema: &'a Schema, mut node: &'a Node) -> Column {
    let mut found = Column {
        type_: "opaque",
        literals: None,
        na: false,
        lo: None,
        hi: None,
    };
    // A bounded walk: a reference cycle ends as `opaque`.
    for _ in 0..32 {
        found.na |= node.na || node.type_ == "na";
        if let Some(range) = node.refine.as_ref().and_then(|r| r.value.as_ref()) {
            let limit = |end: &Option<Literal>, open: Option<bool>| match end {
                Some(Literal::Int(n)) => Some((*n as f64, open == Some(true))),
                Some(Literal::Num(n)) => Some((*n, open == Some(true))),
                _ => None,
            };
            if let Some(lo) = limit(&range.lo, range.lo_open) {
                if found.lo.is_none_or(|old| lo.0 > old.0 || (lo.0 == old.0 && lo.1)) {
                    found.lo = Some(lo);
                }
            }
            if let Some(hi) = limit(&range.hi, range.hi_open) {
                if found.hi.is_none_or(|old| hi.0 < old.0 || (hi.0 == old.0 && hi.1)) {
                    found.hi = Some(hi);
                }
            }
        }
        if node.type_ != "ref" {
            // A declaration of a record has no `type`: its kind says it.
            found.type_ = if node.type_.is_empty() { "record" } else { node.type_ };
            found.literals = node.values.as_ref().map(Vec::len);
            break;
        }
        let target = node.name.as_deref().and_then(|name| schema.types.get(name));
        match target {
            Some(declaration) => node = &declaration.node,
            None => break,
        }
    }
    found
}

/// Whether `law` can produce values for `column`.
fn check_domain(law: Law, size: Option<f64>, name: &str, target: &str, column: &Column) -> Result<(), Finding> {
    let conflict = |why: String| Err((WarningKind::DomainConflict, why));
    if column.is_unknown() {
        return Ok(());
    }
    let fits = match law {
        Law::Uniform => column.is_numeric() || column.levels().is_some(),
        Law::Categorical | Law::Table => column.levels().is_some(),
        _ => column.is_numeric(),
    };
    if !fits {
        return conflict(format!(
            "law `{name}` does not apply to `{target}`, which is {}",
            column.describe()
        ));
    }
    if !law.is_numeric() {
        return Ok(());
    }
    if law == Law::Normal {
        if column.lo.is_some() || column.hi.is_some() {
            return conflict(format!(
                "`{name}` is unbounded, but the values of `{target}` are bounded by its type"
            ));
        }
        return Ok(());
    }
    // Support of the law: nothing below 0, and for a binomial nothing above `size`.
    let discrete = matches!(law, Law::Poisson | Law::Binomial);
    let whole = discrete || column.type_ == "int";
    let lo = column.lo.map(|(n, open)| match (whole, open) {
        (true, true) => (n.floor() + 1.0, false),
        (true, false) => (n.ceil(), false),
        _ => (n, open),
    });
    let hi = column.hi.map(|(n, open)| match (whole, open) {
        (true, true) => (n.ceil() - 1.0, false),
        (true, false) => (n.floor(), false),
        _ => (n, open),
    });
    let zero_excluded = law == Law::LogNormal;
    let below = hi.is_some_and(|(n, open)| n < 0.0 || (n == 0.0 && (open || zero_excluded)));
    let above = size.is_some_and(|size| lo.is_some_and(|(n, open)| n > size || (n == size && open)));
    let empty = matches!((lo, hi), (Some(lo), Some(hi)) if discrete && lo.0 > hi.0);
    if below || above || empty {
        return conflict(format!(
            "law `{name}` cannot produce any value allowed by the type of `{target}`"
        ));
    }
    Ok(())
}

// --- Checks ----------------------------------------------------------------

struct Checker<'a> {
    schema: &'a Schema,
    type_name: &'a str,
    fields: Option<&'a [(String, Node)]>,
    /// Columns already given a law, and a proportion of `na`.
    laws: Vec<String>,
    na: Vec<String>,
}

impl Checker<'_> {
    fn column(&self, name: &str) -> Result<Column, Finding> {
        let unknown = |why: String| (WarningKind::UnknownColumn, why);
        let Some(fields) = self.fields else {
            return Err(unknown(format!(
                "`{}` is not a record or a data frame: it has no column `{name}`",
                self.type_name
            )));
        };
        match fields.iter().find(|(field, _)| field == name) {
            Some((_, node)) => Ok(column(self.schema, node)),
            None => {
                let known: Vec<&str> = fields.iter().map(|(field, _)| field.as_str()).collect();
                Err(unknown(format!(
                    "`{}` has no column `{name}` (columns: {})",
                    self.type_name,
                    known.join(", ")
                )))
            }
        }
    }

    fn numeric(&self, name: &str, role: &str) -> Result<(), Finding> {
        let column = self.column(name)?;
        if column.is_numeric() || column.is_unknown() {
            return Ok(());
        }
        Err((
            WarningKind::BadRelation,
            format!("{role} needs numeric columns, but `{name}` is {}", column.describe()),
        ))
    }

    fn line(&mut self, text: &str) -> Result<(), Finding> {
        let annotation =
            parse(text).map_err(|why| (WarningKind::Unreadable, format!("cannot read `#! gen {text}`: {why}")))?;
        match annotation {
            Annotation::Column { target, parent, spec } => {
                let column = self.column(&target)?;
                let mut levels = None;
                if let Some(parent) = &parent {
                    let given = self.column(parent)?;
                    if *parent == target {
                        return Err((WarningKind::BadRelation, format!("`{target}` cannot depend on itself")));
                    }
                    if !(given.is_category() || given.is_unknown()) {
                        return Err((
                            WarningKind::BadRelation,
                            format!(
                                "`{target} ~ {parent}` needs a categorical `{parent}`, which is {}",
                                given.describe()
                            ),
                        ));
                    }
                    levels = given.levels();
                }
                match spec {
                    Spec::Na(proportion) => {
                        if !(0.0..=1.0).contains(&proportion) {
                            return Err(bad_law(format!(
                                "`na` must be a proportion between 0 and 1, got {proportion}"
                            )));
                        }
                        once(&mut self.na, &target, "a proportion of `na`")?;
                        if proportion > 0.0 && !column.na && !column.is_unknown() {
                            return Err((
                                WarningKind::DomainConflict,
                                format!("the type of `{target}` does not allow `na`: add `| na` to it"),
                            ));
                        }
                        Ok(())
                    }
                    Spec::Law(call) => {
                        let (law, size) = check_call(&call, parent.is_some(), levels)?;
                        once(&mut self.laws, &target, "a law")?;
                        if law == Law::Table && parent.is_none() {
                            return Err((
                                WarningKind::BadRelation,
                                format!("`table` needs a category to depend on: `{target} ~ column: table(...)`"),
                            ));
                        }
                        check_domain(law, size, &call.name, &target, &column)?;
                        // One weight per permitted literal.
                        let weights = call.args.iter().find_map(|(_, value)| match value {
                            Value::List(list) if law == Law::Categorical => Some(list.len()),
                            _ => None,
                        });
                        match (weights, column.levels()) {
                            (Some(given), Some(expected)) if given != expected => Err(bad_law(format!(
                                "`{}` gives {given} weight(s) for the {expected} values of `{target}`",
                                call.name
                            ))),
                            _ => Ok(()),
                        }
                    }
                }
            }
            Annotation::Formula { target, columns, calls } => {
                self.numeric(&target, "a formula")?;
                for name in &columns {
                    self.numeric(name, "a formula")?;
                    if *name == target {
                        return Err((WarningKind::BadRelation, format!("`{target}` cannot depend on itself")));
                    }
                }
                for call in &calls {
                    let (law, _) = check_call(call, false, None)?;
                    if !(law.is_numeric() || law == Law::Uniform) {
                        return Err(bad_law(format!("law `{}` cannot be used in a formula", call.name)));
                    }
                }
                once(&mut self.laws, &target, "a law")
            }
            Annotation::Correlation { left, right, value } => {
                self.numeric(&left, "a correlation")?;
                self.numeric(&right, "a correlation")?;
                if left == right {
                    return Err((
                        WarningKind::BadRelation,
                        format!("a correlation needs two different columns, got `{left}` twice"),
                    ));
                }
                if !(-1.0..=1.0).contains(&value) {
                    return Err(bad_law(format!("a correlation lies between -1 and 1, got {value}")));
                }
                Ok(())
            }
        }
    }
}

fn once(seen: &mut Vec<String>, target: &str, what: &str) -> Result<(), Finding> {
    if seen.iter().any(|name| name == target) {
        return Err((WarningKind::Unreadable, format!("`{target}` already has {what}")));
    }
    seen.push(target.to_string());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::components::error_message::help_data::register_source;
    use crate::processes::parsing::parse_from_string_with_errors;
    use crate::processes::type_checking::type_checker::TypeChecker;

    const TYPES: &str = "type Cat <- \"a\" | \"b\" | \"c\";\n\
        type Positive <- int & (> 0);\n\
        type Vente <- list {\n\
            produit: Cat,\n\
            nom: char,\n\
            actif: bool,\n\
            qte: Positive & (< 100),\n\
            prix: num & (> 0),\n\
            total: num,\n\
            remise: num | na,\n\
            dette: num & (< 0),\n\
            tags: [char]\n\
        };\n";

    /// The codes raised by `lines`, written above `Vente`.
    fn codes(lines: &[&str]) -> Vec<&'static str> {
        let annotations: String = lines.iter().map(|l| format!("#! gen {l}\n")).collect();
        let source = TYPES.replace("type Vente", &format!("{annotations}type Vente"));
        // One file name per source: the cache of sources is per thread.
        let file = "annotations.ty";
        register_source(file, &source);
        let parsed = parse_from_string_with_errors(&source, file);
        assert!(!parsed.has_errors(), "{:?}", parsed.errors);
        let checked = TypeChecker::new(Context::default()).typing_no_panic(&parsed.ast);
        assert!(!checked.has_errors(), "{:?}", checked.get_errors());
        check_annotations(&checked.get_context(), &parsed.ast)
            .iter()
            .map(AnnotationWarning::code)
            .collect()
    }

    fn accepts(line: &str) {
        assert_eq!(codes(&[line]), Vec::<&str>::new(), "{line}");
    }

    fn rejects(line: &str, code: &str) {
        assert_eq!(codes(&[line]), vec![code], "{line}");
    }

    #[test]
    fn accepts_every_documented_form() {
        for line in [
            "produit: categorie(poids = [5, 3, 1])",
            "produit: uniforme()",
            "actif: categorie(poids = [1, 1])",
            "qte: poisson(lambda = 3)",
            "qte: poisson(3)",
            "qte: binomiale(size = 10, p = 0.2)",
            "prix: lognormal(meanlog = 1, sdlog = 0.4)",
            "total: normal(-1.5e2, sd = 2)",
            "remise: na = 0.05",
            "dette: uniforme()",
            "prix ~ produit: lognormal(meanlog = [1.0, 1.5, 2.2], sdlog = 0.3)",
            "total ~ 2.5 * qte + normal(0, 1)",
            "total ~ -(qte + 1) * prix / 2",
            "corr(prix, qte) = -0.4",
            "produit ~ nom: table(x = 1)",
        ] {
            accepts(line);
        }
        assert!(codes(&["remise: normale(0, 1)", "remise: na = 0.1"]).is_empty());
    }

    #[test]
    fn unreadable_or_repeated_lines() {
        rejects("qte poisson(3)", "T058");
        rejects("qte: poisson(3", "T058");
        rejects("qte: poisson(lambda = x)", "T058");
        rejects("qte: poisson(3) extra", "T058");
        rejects("total ~ 2 *", "T058");
        assert_eq!(codes(&["qte: poisson(3)", "qte: uniforme()"]), vec!["T058"]);
    }

    #[test]
    fn unknown_columns() {
        rejects("qty: poisson(3)", "T059");
        rejects("prix ~ product: lognormal()", "T059");
        rejects("total ~ 2 * qty", "T059");
        rejects("corr(prix, qty) = 0.1", "T059");
    }

    #[test]
    fn unknown_laws_and_bad_parameters() {
        rejects("qte: gamma(2)", "T060");
        rejects("qte: poisson(mu = 3)", "T060");
        rejects("qte: poisson(1, 2)", "T060");
        rejects("qte: poisson(lambda = -1)", "T060");
        rejects("qte: poisson(lambda = [1, 2])", "T060");
        rejects("prix: lognormal(sdlog = 0)", "T060");
        rejects("qte: binomiale(size = 1.5)", "T060");
        rejects("produit: categorie(poids = [1, 2])", "T060");
        rejects("produit: categorie(poids = 1)", "T060");
        rejects("prix ~ produit: lognormal(meanlog = [1, 2])", "T060");
        rejects("remise: na = 2", "T060");
        rejects("corr(prix, qte) = 1.5", "T060");
        rejects("total ~ qte + categorie()", "T060");
    }

    #[test]
    fn laws_against_the_domain() {
        rejects("qte: normal(10, 2)", "T061");
        rejects("dette: lognormal()", "T061");
        rejects("dette: poisson(3)", "T061");
        rejects("qte: binomiale(size = 0)", "T061");
        rejects("nom: poisson(3)", "T061");
        rejects("nom: categorie()", "T061");
        rejects("tags: uniforme()", "T061");
        rejects("produit: poisson(3)", "T061");
        rejects("qte: na = 0.1", "T061");
    }

    #[test]
    fn relations_between_the_wrong_columns() {
        rejects("prix ~ qte: lognormal()", "T062");
        rejects("prix ~ prix: lognormal()", "T062");
        rejects("total ~ 2 * nom", "T062");
        rejects("nom ~ 2 * qte", "T062");
        rejects("total ~ total + 1", "T062");
        rejects("corr(prix, produit) = 0.1", "T062");
        rejects("corr(prix, prix) = 0.1", "T062");
        rejects("produit: table()", "T062");
    }
}
