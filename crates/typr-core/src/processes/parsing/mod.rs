#![allow(dead_code)]

pub mod elements;
pub mod indexation;
pub mod lang_token;
pub mod operation_priority;
pub mod type_token;
pub mod types;
pub mod vector_priority;

use crate::components::context::config::Config;
use crate::components::context::config::Target;
use crate::components::error_message::help_data::HelpData;
use crate::components::error_message::syntax_error::SyntaxError;
use crate::components::language::operators::custom_op;
use crate::components::language::operators::Op;
use crate::components::language::var::Var;
use crate::components::language::Lang;
use crate::components::language::ModulePosition;
use crate::components::language::TargetAttr;
use crate::components::r#type::vector_type::ConstructorCategory;
use crate::components::r#type::Type;
use crate::processes::parsing::elements::break_exp;
use crate::processes::parsing::elements::chars;
use crate::processes::parsing::elements::next_exp;
use crate::processes::parsing::elements::parse_elements;
use crate::processes::parsing::elements::path_segment;
use crate::processes::parsing::elements::return_exp;
use crate::processes::parsing::elements::scope;
use crate::processes::parsing::elements::single_element;
use crate::processes::parsing::elements::tag_exp;
use crate::processes::parsing::elements::tuple_exp;
use crate::processes::parsing::elements::variable;
use crate::processes::parsing::elements::variable2;
use crate::processes::parsing::elements::variable_exp;
use crate::processes::parsing::elements::variable_recognizer;
use crate::processes::parsing::elements::vector;
use crate::processes::parsing::elements::Case;
use crate::processes::parsing::types::ltype;
use crate::processes::parsing::types::pascal_case_no_space;
use crate::processes::parsing::types::single_letter_type_alias;
use crate::processes::parsing::types::type_alias;
use nom::branch::alt;
use nom::bytes::complete::tag;
use nom::bytes::complete::take_while1;
use nom::character::complete::line_ending;
use nom::character::complete::multispace0;
use nom::character::complete::multispace1;
use nom::character::complete::not_line_ending;
use nom::combinator::map;
use nom::combinator::opt;
use nom::multi::many0;
use nom::multi::many1;
use nom::multi::separated_list0;
use nom::sequence::delimited;
use nom::sequence::pair;
use nom::sequence::preceded;
use nom::sequence::terminated;
use nom::IResult;
use nom::Parser;
use nom_locate::LocatedSpan;
use std::collections::BTreeMap;
use std::ops::Deref;

type Span<'a> = LocatedSpan<&'a str, String>;

use std::cell::RefCell;

thread_local! {
    static PARSE_ERRORS: RefCell<Vec<SyntaxError>> = const { RefCell::new(Vec::new()) };
}

pub fn push_parse_error(err: SyntaxError) {
    PARSE_ERRORS.with(|e| e.borrow_mut().push(err));
}

/// Like `push_parse_error`, for errors raised inside a combinator that `alt`
/// may retry at the same position: a second report of the same error code at
/// the same offset is dropped.
pub fn push_parse_error_once(err: SyntaxError) {
    let key = |e: &SyntaxError| (e.code(), e.get_help_data().map(|h| (h.get_file_name(), h.get_offset())));
    PARSE_ERRORS.with(|e| {
        let mut errors = e.borrow_mut();
        if !errors.iter().any(|known| key(known) == key(&err)) {
            errors.push(err);
        }
    });
}

pub(crate) fn take_parse_errors() -> Vec<SyntaxError> {
    PARSE_ERRORS.with(|e| e.borrow_mut().drain(..).collect())
}

/// Result of parsing containing the AST and any syntax errors collected
#[derive(Debug, Clone)]
pub struct ParseResult {
    pub ast: Lang,
    pub errors: Vec<SyntaxError>,
}

impl ParseResult {
    pub fn new(ast: Lang) -> Self {
        let errors = take_parse_errors();
        ParseResult { ast, errors }
    }

    pub fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }

    pub fn get_ast(&self) -> &Lang {
        &self.ast
    }

    pub fn get_clean_ast(&self) -> Lang {
        self.ast.clone()
    }
}

fn pattern_var(s: Span) -> IResult<Span, (Vec<Lang>, Option<String>)> {
    let res = alt((tag_exp, variable2)).parse(s);
    match res {
        Ok((s, Lang::Tag { name, value: val, .. })) => {
            if let Lang::Variable {
                name: name2,
                is_opaque: mutopa,
                related_type: typ,
                help_data: h,
            } = *val
            {
                Ok((
                    s,
                    (
                        vec![Lang::Variable {
                            name: name2.to_string(),
                            is_opaque: mutopa,
                            related_type: typ,
                            help_data: h.clone(),
                        }],
                        Some(name.to_string()),
                    ),
                ))
            } else {
                Ok((s, (vec![], Some(name.to_string()))))
            }
        }
        Ok((
            s,
            Lang::Variable {
                name,
                is_opaque: mutopa,
                related_type: typ,
                help_data: h,
            },
        )) => Ok((
            s,
            (
                vec![Lang::Variable {
                    name,
                    is_opaque: mutopa,
                    related_type: typ,
                    help_data: h.clone(),
                }],
                None,
            ),
        )),
        Err(r) => Err(r),
        _ => todo!(),
    }
}

fn single_parse(s: Span) -> IResult<Span, Lang> {
    let (rest, mut lang) = single_parse_impl(s)?;
    lang.set_help_data_end(rest.location_offset());
    Ok((rest, lang))
}

fn single_parse_impl(s: Span) -> IResult<Span, Lang> {
    let res = (parse_elements, opt(terminated(tag(";"), multispace0))).parse(s);
    match res {
        Ok((s, (exp, Some(_)))) => Ok((s, exp)),
        Ok((s, (exp, None))) => {
            push_parse_error(SyntaxError::ForgottenSemicolon(exp.clone().into()));
            Ok((s, exp))
        }
        Err(r) => Err(r),
    }
}

fn equality_operator(s: Span) -> IResult<Span, Span> {
    terminated(alt((tag("="), tag("<-"))), multispace0).parse(s)
}

fn base_let_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = base_let_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn base_let_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("let"), multispace0),
        pattern_var,
        opt(preceded(terminated(tag(":"), multispace0), ltype)),
        equality_operator,
        single_parse,
    )
        .parse(s);
    match res {
        Ok((
            s,
            (
                _let,
                (pat_var, None),
                typ,
                _eq,
                Lang::Function {
                    parameters: params,
                    return_type: ty,
                    body,
                    help_data: h,
                },
            ),
        )) if !params.is_empty() => {
            let newvar = Var::from_language(pat_var[0].clone())
                .unwrap()
                .set_type_raw(params[0].1.clone());
            if let Lang::Variable { name, help_data, .. } = &pat_var[0] {
                if name.chars().next().is_some_and(|c| c.is_uppercase()) {
                    push_parse_error(SyntaxError::LetInsteadOfType {
                        name: name.clone(),
                        help_data: help_data.clone(),
                    });
                }
            }
            Ok((
                s,
                vec![Lang::Let {
                    variable: Box::new(newvar.to_language()),
                    r#type: typ.unwrap_or(Type::Empty(HelpData::default())),
                    expression: Box::new(Lang::Function {
                        parameters: params,
                        return_type: ty,
                        body,
                        help_data: h,
                    }),
                    is_public: false,
                    is_testable: false,
                    is_export: false,
                    help_data: _let.into(),
                }],
            ))
        }
        Ok((s, (_let, (pat_var, None), typ, _eq, body))) => {
            if let Lang::Variable { name, help_data, .. } = &pat_var[0] {
                if name.chars().next().is_some_and(|c| c.is_uppercase()) {
                    push_parse_error(SyntaxError::LetInsteadOfType {
                        name: name.clone(),
                        help_data: help_data.clone(),
                    });
                }
            }
            Ok((
                s,
                vec![Lang::Let {
                    variable: Box::new(pat_var[0].clone()),
                    r#type: typ.clone().unwrap_or(Type::Empty(HelpData::default())),
                    expression: Box::new(body),
                    is_public: false,
                    is_testable: false,
                    is_export: false,
                    help_data: _let.into(),
                }],
            ))
        }
        Ok((s, (_let, (pat_var, Some(_)), typ, eq, body))) => {
            if pat_var.len() == 1 {
                Ok((
                    s,
                    vec![Lang::Let {
                        variable: Box::new(pat_var[0].clone()),
                        r#type: typ.clone().unwrap_or(Type::Empty(HelpData::default())),
                        expression: Box::new(Lang::Operator {
                            operator: Op::Dollar(HelpData::default()),
                            rhs: Box::new(Lang::Number {
                                value: 0.0,
                                help_data: eq.into(),
                            }),
                            lhs: Box::new(body),
                            help_data: pat_var.into(),
                        }),
                        is_public: false,
                        is_testable: false,
                        is_export: false,
                        help_data: _let.into(),
                    }],
                ))
            } else {
                Ok((
                    s,
                    pat_var
                        .iter()
                        .map(|x| Lang::Let {
                            variable: Box::new(x.clone()),
                            r#type: typ.clone().unwrap_or(Type::Empty(HelpData::default())),
                            expression: Box::new(body.clone()),
                            is_public: false,
                            is_testable: false,
                            is_export: false,
                            help_data: HelpData::default(),
                        })
                        .collect::<Vec<_>>(),
                ))
            }
        }
        Err(r) => Err(r),
    }
}

fn let_tuple_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = let_tuple_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn let_tuple_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("let"), multispace0),
        tuple_exp,
        opt(preceded(terminated(tag(":"), multispace0), ltype)),
        equality_operator,
        single_parse,
    )
        .parse(s);
    match res {
        Ok((
            s,
            (
                _let,
                Lang::Tuple {
                    value: elements,
                    help_data: _th,
                },
                typ,
                _eq,
                body,
            ),
        )) => {
            // Arity check only when the source is syntactically a tuple literal
            // (`:{...}`) — the only case where the element count is known without
            // type-checking. A generic expression (function call, variable, ...)
            // still falls through to the existing generic tuple-indexing checks.
            if let Lang::Tuple {
                value: body_elements, ..
            } = &body
            {
                if elements.len() != body_elements.len() {
                    push_parse_error(SyntaxError::TupleDestructureArityMismatch {
                        expected: elements.len(),
                        found: body_elements.len(),
                        help_data: _th.clone(),
                    });
                }
            }

            let tmp_name = "__tuple_tmp__";
            let tmp_var = Var::from_name(tmp_name).to_language();

            // First: let __tuple_tmp__ <- body;
            let tmp_let = Lang::Let {
                variable: Box::new(tmp_var.clone()),
                r#type: typ.unwrap_or(Type::Empty(HelpData::default())),
                expression: Box::new(body),
                is_public: false,
                is_testable: false,
                is_export: false,
                help_data: _let.into(),
            };

            // Then: let a <- 1.__tuple_tmp__; let b <- 2.__tuple_tmp__; ...
            let mut result = vec![tmp_let];
            for (i, elem) in elements.iter().enumerate() {
                if let Lang::Variable { name, .. } = elem {
                    if name == "_" {
                        continue; // skip wildcard
                    }
                }
                result.push(Lang::Let {
                    variable: Box::new(elem.clone()),
                    r#type: Type::Empty(HelpData::default()),
                    expression: Box::new(Lang::Operator {
                        operator: Op::Dot(HelpData::default()),
                        rhs: Box::new(Lang::Integer {
                            value: (i + 1) as i32,
                            help_data: HelpData::default(),
                        }),
                        lhs: Box::new(tmp_var.clone()),
                        help_data: HelpData::default(),
                    }),
                    is_public: false,
                    is_testable: false,
                    is_export: false,
                    help_data: HelpData::default(),
                });
            }

            Ok((s, result))
        }
        Ok(_) => unreachable!("tuple_exp always returns Lang::Tuple"),
        Err(r) => Err(r),
    }
}

fn let_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = let_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn let_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        opt(terminated(
            alt((tag("@export"), tag("@pub"), tag("@testable"))),
            multispace0,
        )),
        base_let_exp,
    )
        .parse(s);
    match res {
        Ok((s, (None, le))) => Ok((s, le)),
        Ok((s, (Some(annotation), le))) => {
            // `@export` → public + testable + exported in R package (RFC-TR-032).
            // `@pub`    → public + testable (RFC-TR-032, §3.2).
            // `@testable` → private but exposed as `M$.test_<name>` in test builds.
            let frag = *annotation.fragment();
            let is_pub = frag == "@pub" || frag == "@export";
            let is_test = frag == "@testable" || frag == "@pub" || frag == "@export";
            let is_exp = frag == "@export";
            let new_le = le
                .iter()
                .map(|x| match x {
                    Lang::Let {
                        variable: var,
                        r#type: typ,
                        expression: body,
                        is_public: _,
                        is_testable: _,
                        is_export: _,
                        help_data: h,
                    } => {
                        let parsed = Var::from_language(var.deref().clone()).unwrap();
                        if is_pub && parsed.is_hidden() {
                            push_parse_error(SyntaxError::PublicHiddenName {
                                name: parsed.get_name(),
                                annotation: frag.to_string(),
                                help_data: parsed.get_help_data(),
                            });
                        }
                        let vari = parsed.to_language();
                        Lang::Let {
                            variable: Box::new(vari),
                            r#type: typ.clone(),
                            expression: body.clone(),
                            is_public: is_pub,
                            is_testable: is_test,
                            is_export: is_exp,
                            help_data: h.clone(),
                        }
                    }
                    lan => lan.clone(),
                })
                .collect();
            Ok((s, new_le))
        }
        Err(r) => Err(r),
    }
}

/// Parses a `typeconstructor` declaration that registers a new type constructor:
///   `typeconstructor Tibble[N] record;`
///   `typeconstructor Matrix[N, M, T] recursive;`
fn typeconstructor_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = typeconstructor_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn typeconstructor_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("typeconstructor"), multispace0),
        pascal_case_no_space,
        delimited(
            terminated(tag("["), multispace0),
            separated_list0(terminated(tag(","), multispace0), terminated(ltype, multispace0)),
            terminated(tag("]"), multispace0),
        ),
        terminated(alt((tag("recursive"), tag("record"))), multispace0),
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_kw, (name, h), params, category, _semi))) => {
            let category = match *category.fragment() {
                "recursive" => ConstructorCategory::Recursive,
                _ => ConstructorCategory::Record,
            };
            Ok((
                s,
                vec![Lang::TypeConstructor {
                    name,
                    parameters: params,
                    category,
                    help_data: h,
                }],
            ))
        }
        Err(r) => Err(r),
    }
}

/// Detects `type X <- ...;` / `opaque X <- ...;` where the alias name is a single
/// uppercase letter — reserved for generic type variables (`T`, `U`, ...) elsewhere in
/// the grammar. Without this dedicated parser, `type_alias`/`base_type_exp` simply fail
/// to match (`pascal_case_no_space` requires 2+ characters) and the whole statement falls
/// through to a much later, permissive alternative that treats the bare `type`/`opaque`
/// keyword as a variable reference — silently dropping the rest of the line with no error
/// (see bug_single_letter_alias_name_unparseable). Parses the full statement so nothing is
/// lost from the AST, but flags it as a fatal `SingleLetterTypeName` error: single-letter
/// alias names are forbidden outright (not legalized) to avoid colliding with generics.
fn single_letter_type_name_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = single_letter_type_name_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn single_letter_type_name_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        opt(terminated(alt((tag("@export"), tag("@pub"))), multispace0)),
        terminated(alt((tag("type"), tag("opaque"))), multispace0),
        single_letter_type_alias,
        equality_operator,
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_pub, _kw, Type::Alias(name, params, _, h), _eq, ty, _))) => {
            push_parse_error(SyntaxError::SingleLetterTypeName {
                name: name.clone(),
                help_data: h.clone(),
            });
            let h2 = if !params.is_empty() {
                params[0].clone().into()
            } else {
                HelpData::default()
            };
            let vari = Var::from_name(&name)
                .set_type(Type::Params(params.clone(), h2))
                .to_language();
            Ok((
                s,
                vec![Lang::Alias {
                    identifier: Box::new(vari),
                    parameters: params,
                    target_type: ty,
                    is_public: false,
                    is_export: false,
                    help_data: h,
                }],
            ))
        }
        Ok((s, (_pub, kw, _, _eq, _ty2, _))) => Ok((s, vec![Lang::Empty(kw.into())])),
        Err(r) => Err(r),
    }
}

fn base_type_exp(s: Span) -> IResult<Span, Lang> {
    let (rest, mut lang) = base_type_exp_impl(s)?;
    lang.set_help_data_end(rest.location_offset());
    Ok((rest, lang))
}

fn base_type_exp_impl(s: Span) -> IResult<Span, Lang> {
    let res = (
        terminated(tag("type"), multispace0),
        type_alias,
        equality_operator,
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_ty, Type::Alias(name, params, _, h), _eq, ty, _))) => {
            let h2 = if !params.is_empty() {
                params[0].clone().into()
            } else {
                HelpData::default()
            };
            let vari = Var::from_name(&name)
                .set_type(Type::Params(params.clone(), h2))
                .to_language();
            Ok((
                s,
                Lang::Alias {
                    identifier: Box::new(vari),
                    parameters: params,
                    target_type: ty,
                    is_public: false,
                    is_export: false,
                    help_data: h,
                },
            ))
        }
        Ok((s, (_ty, _, _eq, _ty2, _))) => Ok((s, Lang::Empty(_ty.into()))),
        Err(r) => Err(r),
    }
}

fn type_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = type_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn type_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        opt(terminated(alt((tag("@export"), tag("@pub"))), multispace0)),
        base_type_exp,
    )
        .parse(s);
    match res {
        Ok((
            s,
            (
                Some(annotation),
                Lang::Alias {
                    identifier: var,
                    parameters: params,
                    target_type: typ,
                    help_data: h,
                    ..
                },
            ),
        )) => {
            // `@export` → public + exported in R package (mirrors `Let`'s RFC-TR-032).
            // `@pub`    → public only.
            let is_exp = *annotation.fragment() == "@export";
            Ok((
                s,
                vec![Lang::Alias {
                    identifier: var,
                    parameters: params,
                    target_type: typ,
                    is_public: true,
                    is_export: is_exp,
                    help_data: h,
                }],
            ))
        }
        Ok((
            s,
            (
                None,
                Lang::Alias {
                    identifier: var,
                    parameters: params,
                    target_type: typ,
                    help_data: h,
                    ..
                },
            ),
        )) => {
            let vari = Var::from_language(var.deref().clone()).unwrap().to_language();
            Ok((
                s,
                vec![Lang::Alias {
                    identifier: Box::new(vari),
                    parameters: params,
                    target_type: typ,
                    is_public: false,
                    is_export: false,
                    help_data: h,
                }],
            ))
        }
        Err(r) => Err(r),
        _ => todo!(),
    }
}

/// Detects `type <lowercase_var> <- <expr>` which should be `let` instead.
/// Parses the full expression and returns a `Lang::Let` with a push_parse_error.
fn type_instead_of_let_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = type_instead_of_let_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn type_instead_of_let_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        opt(terminated(tag("@pub"), multispace0)),
        terminated(tag("type"), multispace0),
        terminated(variable_exp, multispace0),
        equality_operator,
        single_parse,
    )
        .parse(s);
    match res {
        Ok((s, (pub_ann, type_kw, (name, h), _eq, body))) => {
            push_parse_error(SyntaxError::TypeInsteadOfLet {
                name: name.clone(),
                help_data: h.clone(),
            });
            let is_pub = pub_ann.is_some();
            Ok((
                s,
                vec![Lang::Let {
                    variable: Box::new(Lang::Variable {
                        name,
                        is_opaque: false,
                        related_type: Type::Empty(HelpData::default()),
                        help_data: h,
                    }),
                    r#type: Type::Empty(type_kw.clone().into()),
                    expression: Box::new(body),
                    is_public: is_pub,
                    is_testable: is_pub,
                    is_export: false,
                    help_data: type_kw.into(),
                }],
            ))
        }
        Err(r) => Err(r),
    }
}

fn base_opaque_exp(s: Span) -> IResult<Span, Lang> {
    let (rest, mut lang) = base_opaque_exp_impl(s)?;
    lang.set_help_data_end(rest.location_offset());
    Ok((rest, lang))
}

fn base_opaque_exp_impl(s: Span) -> IResult<Span, Lang> {
    let res = (
        terminated(tag("opaque"), multispace0),
        type_alias,
        equality_operator,
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_ty, Type::Alias(name, params, _, h), _eq, ty, _))) => {
            let vari = Var::from_name(&name)
                .set_type(Type::Params(params.clone(), params.clone().into()))
                .set_opacity(true)
                .to_language();
            Ok((
                s,
                Lang::Alias {
                    identifier: Box::new(vari),
                    parameters: params,
                    target_type: ty,
                    is_public: false,
                    is_export: false,
                    help_data: h,
                },
            ))
        }
        Ok((s, (_ty, _, _eq, _ty2, _))) => Ok((s, Lang::Empty(_ty.into()))),
        Err(r) => Err(r),
    }
}

fn opaque_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = opaque_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn opaque_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        opt(terminated(alt((tag("@export"), tag("@pub"))), multispace0)),
        base_opaque_exp,
    )
        .parse(s);
    match res {
        Ok((
            s,
            (
                Some(annotation),
                Lang::Alias {
                    identifier: var,
                    parameters: params,
                    target_type: typ,
                    help_data: h,
                    ..
                },
            ),
        )) => {
            let is_exp = *annotation.fragment() == "@export";
            let vari = Var::from_language(var.deref().clone())
                .unwrap()
                .set_opacity(true)
                .to_language();
            Ok((
                s,
                vec![Lang::Alias {
                    identifier: Box::new(vari),
                    parameters: params,
                    target_type: typ,
                    is_public: true,
                    is_export: is_exp,
                    help_data: h,
                }],
            ))
        }
        Ok((
            s,
            (
                None,
                Lang::Alias {
                    identifier: var,
                    parameters: params,
                    target_type: typ,
                    help_data: h,
                    ..
                },
            ),
        )) => {
            let vari = Var::from_language(var.deref().clone())
                .unwrap()
                .set_opacity(true)
                .to_language();
            Ok((
                s,
                vec![Lang::Alias {
                    identifier: Box::new(vari),
                    parameters: params,
                    target_type: typ,
                    is_public: false,
                    is_export: false,
                    help_data: h,
                }],
            ))
        }
        Err(r) => Err(r),
        _ => todo!(),
    }
}

pub fn module(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = module_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn module_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("module"), multispace0),
        terminated(variable_recognizer, multispace0),
        terminated(tag("{"), multispace0),
        base_parse,
        terminated(tag("}"), multispace0),
        opt(terminated(tag(";"), multispace0)),
    )
        .parse(s);
    match res {
        Ok((s, (modu, (name, _), _op, v, _cl, _dv))) => Ok((
            s,
            vec![Lang::Module {
                name,
                body: v,
                module_position: ModulePosition::Internal,
                config: Config::default(),
                help_data: modu.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn import_module(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = import_module_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn import_module_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("import"), multispace0),
        terminated(variable_recognizer, multispace0),
        opt((
            terminated(tag("as"), multispace0),
            terminated(variable_recognizer, multispace0),
        )),
        opt(terminated(tag(";"), multispace0)),
    )
        .parse(s);
    match res {
        Ok((s, (import_kw, (name, _), None, _))) => Ok((
            s,
            vec![Lang::ModuleImport {
                value: name,
                help_data: import_kw.into(),
            }],
        )),
        Ok((s, (_, (name, h), Some((_, (alias, _))), _))) => {
            let module_var = Lang::Variable {
                name,
                is_opaque: false,
                related_type: Type::Empty(HelpData::default()),
                help_data: h.clone(),
            };
            let alias_var = Var::from_name(&alias).to_language();
            Ok((
                s,
                vec![Lang::Let {
                    variable: Box::new(alias_var),
                    r#type: Type::Empty(HelpData::default()),
                    expression: Box::new(module_var),
                    is_public: false,
                    is_testable: false,
                    is_export: false,
                    help_data: h,
                }],
            ))
        }
        Err(r) => Err(r),
    }
}

fn import_from_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = import_from_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn import_from_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("@importFrom"), multispace1),
        terminated(
            take_while1(|c: char| c.is_alphanumeric() || c == '.' || c == '_'),
            multispace1,
        ),
        many1(terminated(
            take_while1(|c: char| c.is_alphanumeric() || c == '.' || c == '_'),
            multispace0,
        )),
        opt(terminated(tag(";"), multispace0)),
    )
        .parse(s);
    match res {
        Ok((s, (kw, pkg, fns, _))) => Ok((
            s,
            vec![Lang::ImportFrom {
                package: pkg.fragment().to_string(),
                functions: fns.iter().map(|f| f.fragment().to_string()).collect(),
                help_data: kw.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn assign(s: Span) -> IResult<Span, Vec<Lang>> {
    if let Ok((rest, (root, field))) =
        (variable, preceded(terminated(tag("."), multispace0), variable)).parse(s.clone())
    {
        let dot_rest = rest.fragment();
        if dot_rest.trim_start().starts_with("<-") || dot_rest.trim_start().starts_with("=") {
            let field_name = match &field.0 {
                Lang::Variable { name, .. } => name.clone(),
                _ => "field".to_string(),
            };
            push_parse_error(SyntaxError::DotFieldAssignment {
                field: field_name,
                help_data: root.0.get_help_data(),
            });
            return Err(nom::Err::Error(nom::error::Error::new(s, nom::error::ErrorKind::Tag)));
        }
    }
    let (rest, mut v) = assign_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

/// Left-hand side of a reassignment: a variable, optionally followed by a
/// `$field` chain (`d$b <- true;`, `d$b$c <- 1;`) to update a list field in
/// place. Built as nested `Op::Dollar` nodes with the same operand roles as an
/// ordinary `$` access (`rhs` = receiver, `lhs` = field name).
fn assign_target(s: Span) -> IResult<Span, (Lang, Case)> {
    let (s, (var, case)) = variable(s)?;
    let (s, fields) = many0(preceded(terminated(tag("$"), multispace0), variable)).parse(s)?;
    let target = fields.into_iter().fold(var, |receiver, (field, _)| Lang::Operator {
        operator: Op::Dollar(field.get_help_data()),
        help_data: receiver.get_help_data(),
        rhs: Box::new(receiver),
        lhs: Box::new(field),
    });
    Ok((s, (target, case)))
}

fn assign_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        assign_target,
        alt((terminated(tag("="), multispace0), terminated(tag("<-"), multispace0))),
        parse_elements,
        opt(terminated(tag(";"), multispace0)),
    )
        .parse(s);
    match res {
        Ok((s, ((var, _), _eq, exp, Some(_)))) => Ok((
            s,
            vec![Lang::Assign {
                identifier: Box::new(var.clone()),
                expression: Box::new(exp),
                help_data: var.into(),
            }],
        )),
        Ok((s, ((var, _), _eq, exp, None))) => {
            push_parse_error(SyntaxError::ForgottenSemicolon(exp.clone().into()));
            let assign = Lang::Assign {
                identifier: Box::new(var.clone()),
                expression: Box::new(exp),
                help_data: var.into(),
            };
            Ok((s, vec![assign]))
        }
        Err(r) => Err(r),
    }
}

fn comment(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = comment_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn comment_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (tag("#"), not_line_ending, opt(line_ending), multispace0).parse(s);
    match res {
        Ok((s, (_hashtag, txt, _, _))) => Ok((
            s,
            vec![Lang::Comment {
                value: txt.to_string(),
                help_data: _hashtag.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

/// Recognizes a `//`-style comment (the C/JS/R convention) and treats it
/// exactly like a real `#`-comment — consumed to end of line, dropped from
/// the AST, non-fatal — but flags a recoverable `WrongCommentSyntax` error:
/// TypR only ever uses `#`. Without this, `//` used to silently tokenize as
/// a (dead) division-like operator and fail much later with a confusing
/// "function `//` not defined" type error; now that the dead-operator
/// tokenizer entry for `//` is gone (see `operators.rs::op()`), it would
/// otherwise leave unparseable trailing text that gets silently dropped
/// from the AST instead — this dedicated parser keeps the common typo both
/// harmless (no code loss) and visible (a located warning).
fn wrong_comment(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = wrong_comment_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn wrong_comment_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (tag("//"), not_line_ending, opt(line_ending), multispace0).parse(s);
    match res {
        Ok((s, (slashes, txt, _, _))) => {
            push_parse_error(SyntaxError::WrongCommentSyntax(slashes.clone().into()));
            Ok((
                s,
                vec![Lang::Comment {
                    value: txt.to_string(),
                    help_data: slashes.into(),
                }],
            ))
        }
        Err(r) => Err(r),
    }
}

pub fn simple_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = simple_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn simple_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (parse_elements, opt(terminated(tag(";"), multispace0))).parse(s);
    match res {
        Ok((s, (lang, Some(_)))) => Ok((s, vec![lang])),
        Ok((s, (lang, None))) => {
            push_parse_error(SyntaxError::ForgottenSemicolon(lang.clone().into()));
            Ok((s, vec![lang]))
        }
        Err(r) => Err(r),
    }
}

fn mod_imp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = mod_imp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn mod_imp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("mod"), multispace0),
        terminated(variable_exp, multispace0),
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_mod, (name, _), _sc))) => Ok((
            s,
            vec![Lang::ModuleImport {
                value: name.to_string(),
                help_data: _mod.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn import_var(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = import_var_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn import_var_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("use"), multispace0),
        variable,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_use, (lang, case), _sc))) => {
            let res = match case {
                Case::Maj => Var::from_language(lang).unwrap().to_alias_lang(),
                _ => Var::from_language(lang).unwrap().to_let(),
            };
            Ok((s, vec![res]))
        }
        Err(r) => Err(r),
    }
}

fn import_type(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = import_type_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn import_type_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("use"), multispace0),
        type_alias,
        terminated(tag(";"), multispace0),
    )
        .parse(s);

    match res {
        Ok((s, (_use, alias, _sc))) => Ok((
            s,
            vec![Lang::Import {
                value: alias,
                help_data: _use.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn tests(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = tests_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn tests_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (tag("Test"), delimited(tag("["), base_parse, tag("]"))).parse(s);
    match res {
        Ok((s, (_t, body))) => Ok((
            s,
            vec![Lang::Test {
                value: body,
                help_data: _t.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn library(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = library_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn library_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (tag("library("), variable_exp, tag(")"), opt(tag(";")), multispace0).parse(s);

    match res {
        Ok((s, (_lib, (var, h), _cl, Some(_col), _))) => Ok((
            s,
            vec![Lang::Library {
                value: var,
                help_data: h.clone(),
            }],
        )),
        Ok((_, (_lib, _var, _cl, None, _))) => {
            panic!("You forgot to put a ';' at the end of the line")
        }
        Err(r) => Err(r),
    }
}

fn use_item_exp(s: Span) -> IResult<Span, crate::components::language::use_lang::UseItem> {
    use crate::components::language::use_lang::UseItem;
    // Parse: Ident (as Ident)?
    let res = (
        terminated(path_segment, multispace0),
        opt(preceded(
            pair(tag("as"), multispace0),
            terminated(path_segment, multispace0),
        )),
    )
        .parse(s);
    match res {
        Ok((s, ((name, _), alias_opt))) => {
            let alias = alias_opt.map(|(alias_name, _)| alias_name);
            Ok((s, UseItem { name, alias }))
        }
        Err(r) => Err(r),
    }
}

fn use_items_selector(s: Span) -> IResult<Span, crate::components::language::use_lang::UseSelector> {
    use crate::components::language::use_lang::UseSelector;
    let res = (
        pair(tag("{"), multispace0),
        separated_list0(pair(tag(","), multispace0), use_item_exp),
        opt(pair(tag(","), multispace0)),
        pair(tag("}"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_, items, _, _))) => Ok((s, UseSelector::Items(items))),
        Err(r) => Err(r),
    }
}

fn use_selector_exp(s: Span) -> IResult<Span, crate::components::language::use_lang::UseSelector> {
    use crate::components::language::use_lang::UseSelector;
    alt((
        map(terminated(tag("*"), multispace0), |_| UseSelector::Wildcard),
        use_items_selector,
    ))
    .parse(s)
}

fn use_module_directive(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = use_module_directive_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn use_module_directive_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    use crate::components::language::use_lang::UseSelector;

    // Parse: use FirstSeg :: ...
    let res = (
        terminated(tag("use"), multispace0),
        terminated(path_segment, multispace0),
        pair(tag("::"), multispace0),
    )
        .parse(s);

    let (s, (use_kw, (first_seg, _), _)) = res?;

    let mut path = vec![first_seg];
    let mut current_s = s;
    let selector;

    loop {
        match use_selector_exp(current_s.clone()) {
            Ok((s2, sel)) => {
                selector = sel;
                current_s = s2;
                break;
            }
            Err(_) => match terminated(path_segment, multispace0).parse(current_s.clone()) {
                Ok((s2, (seg, _))) => {
                    let colon_res: IResult<Span, (Span, Span)> = pair(tag("::"), multispace0).parse(s2.clone());
                    match colon_res {
                        Ok((s3, _)) => {
                            path.push(seg);
                            current_s = s3;
                        }
                        Err(_) => {
                            use crate::components::language::use_lang::UseItem;
                            selector = UseSelector::Items(vec![UseItem { name: seg, alias: None }]);
                            current_s = s2;
                            break;
                        }
                    }
                }
                Err(e) => return Err(e),
            },
        }
    }

    let res = terminated(tag(";"), multispace0).parse(current_s);
    let (s, _) = res?;

    Ok((
        s,
        vec![Lang::UseModule {
            module_path: path,
            selector,
            help_data: use_kw.into(),
        }],
    ))
}

fn use_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = use_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn use_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        tag("use("),
        chars,
        tag(", "),
        alt((vector, chars)),
        terminated(tag(");"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (us, lib, _, members, _))) => Ok((
            s,
            vec![Lang::Use {
                lang: Box::new(lib),
                members: Box::new(members),
                help_data: us.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn custom_operators(s: Span) -> IResult<Span, (String, HelpData)> {
    let res = custom_op.parse(s);
    match res {
        Ok((s, co)) => Ok((s, (co.clone().to_string(), co.into()))),
        Err(r) => Err(r),
    }
}

fn return_stmt(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = return_stmt_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn return_stmt_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let (s, e) = return_exp(s)?;
    Ok((s, vec![e]))
}

fn stmt_exp(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = stmt_exp_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn stmt_exp_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (parse_elements, terminated(tag(";"), multispace0)).parse(s);
    match res {
        Ok((s, (lang, _))) => Ok((s, vec![lang])),
        Err(r) => Err(r),
    }
}

fn head_lang(lang: &Lang) -> Option<Lang> {
    match lang {
        Lang::Variable { .. } => Some(lang.clone()),
        Lang::Operator {
            operator: Op::Pipe(_) | Op::Dot(_) | Op::RecordUpdate(_) | Op::RecordExtend(_),
            rhs,
            ..
        } => head_lang(rhs),
        _ => None,
    }
}

fn implicit_mutate(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = implicit_mutate_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn implicit_mutate_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (parse_elements, terminated(tag("!;"), multispace0)).parse(s);
    match res {
        Ok((s, (expr, excl))) => match head_lang(&expr) {
            Some(lhs) => Ok((
                s,
                vec![Lang::Assign {
                    identifier: Box::new(lhs),
                    expression: Box::new(expr),
                    help_data: excl.into(),
                }],
            )),
            None => {
                push_parse_error(SyntaxError::MutationTargetNotAssignable(expr.clone().into()));
                Err(nom::Err::Error(nom::error::Error::new(s, nom::error::ErrorKind::Tag)))
            }
        },
        Err(r) => Err(r),
    }
}

fn signature_variable(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = signature_variable_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn signature_variable_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        tag("@"),
        alt((variable_recognizer, custom_operators)),
        terminated(tag(":"), multispace0),
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (at, (name, h), _col, typ, _))) => {
            let var2 = Var::from_name(&name).set_help_data(h).set_type(typ.clone());
            Ok((
                s,
                vec![Lang::Signature {
                    identifier: var2,
                    target_type: typ,
                    help_data: at.into(),
                    externs: Default::default(),
                }],
            ))
        }
        Err(r) => Err(r),
    }
}

fn signature_opaque(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = signature_opaque_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn signature_opaque_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        tag("@"),
        type_alias,
        terminated(tag(":"), multispace0),
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (at, Type::Alias(name, _params, _, h), _, typ, _))) => {
            let var2 = Var::from_name(&name).set_help_data(h.clone()).set_type(typ.clone());
            Ok((
                s,
                vec![Lang::Signature {
                    identifier: var2,
                    target_type: typ,
                    help_data: at.into(),
                    externs: Default::default(),
                }],
            ))
        }
        Ok((_s, (_, _, _, _, _))) => todo!(),
        Err(r) => Err(r),
    }
}

fn signature_extern(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = signature_extern_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn signature_extern_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        tag("@extern"),
        multispace1,
        opt((
            take_while1(|c: char| c.is_alphanumeric() || c == '_' || c == '.'),
            tag("::"),
        )),
        alt((variable_recognizer, custom_operators)),
        terminated(tag(":"), multispace0),
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (at, _, pkg_prefix, (name, h), _col, typ, _))) => {
            let r_name = pkg_prefix.as_ref().map(|(pkg, _)| format!("{}::{}", pkg, name));
            let typr_name = match &pkg_prefix {
                Some((pkg, _)) => format!("{}::{}", pkg, name),
                None => name.clone(),
            };
            let var2 = Var::from_name(&typr_name).set_help_data(h).set_type(typ.clone());
            Ok((
                s,
                vec![Lang::Signature {
                    identifier: var2,
                    target_type: typ,
                    help_data: at.into(),
                    externs: BTreeMap::from([(Target::R, r_name)]),
                }],
            ))
        }
        Err(r) => Err(r),
    }
}

/// `@extern base::Sys.sleep: T;` — the R name is not a TypR identifier (a dot or
/// a capital). The R name belongs in `@extern(r = "...")`; reports S022 with the
/// rewritten declaration and consumes the signature so nothing cascades.
fn signature_extern_r_name(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, (_at, _, pkg, name_span, _, body, _)) = (
        tag("@extern"),
        multispace1,
        opt((
            take_while1(|c: char| c.is_alphanumeric() || c == '_' || c == '.'),
            tag("::"),
        )),
        take_while1(|c: char| c.is_alphanumeric() || c == '_' || c == '.'),
        terminated(tag(":"), multispace0),
        nom::bytes::complete::take_till(|c: char| c == ';'),
        terminated(tag(";"), multispace0),
    )
        .parse(s.clone())?;
    let name = name_span.fragment().to_string();
    if !(name.contains('.') || name.chars().next().is_some_and(|c| c.is_uppercase())) {
        return Err(nom::Err::Error(nom::error::Error::new(s, nom::error::ErrorKind::Tag)));
    }
    let r_name = match pkg {
        Some((pkg, _)) => format!("{}::{}", pkg.fragment(), name),
        None => name.clone(),
    };
    let typr_name = name.replace('.', "_").to_lowercase();
    push_parse_error(SyntaxError::ExternRName {
        suggestion: format!("@extern(r = \"{}\") {}: {};", r_name, typr_name, body.fragment().trim()),
        written: name,
        help_data: name_span.into(),
    });
    Ok((rest, vec![]))
}

/// A target name (`r`, `rust`). An unknown one is a syntax error (S021), never
/// silently ignored (rfcs/0032-compilation-targets.md §5).
fn target_name(s: Span) -> IResult<Span, Target> {
    let (rest, word) = take_while1(|c: char| c.is_ascii_alphanumeric() || c == '_').parse(s.clone())?;
    match word.fragment().parse::<Target>() {
        Ok(t) => Ok((rest, t)),
        Err(name) => {
            push_parse_error(SyntaxError::UnknownTarget {
                name,
                help_data: s.into(),
            });
            Err(nom::Err::Error(nom::error::Error::new(
                rest,
                nom::error::ErrorKind::Tag,
            )))
        }
    }
}

/// `(r = "stats::median", rust = "typr_std::stats::median")`
fn extern_args(s: Span) -> IResult<Span, BTreeMap<Target, Option<String>>> {
    let entry = (
        terminated(target_name, multispace0),
        terminated(tag("="), multispace0),
        delimited(
            tag("\""),
            nom::bytes::complete::take_while(|c: char| c != '"'),
            tag("\""),
        ),
    );
    let (rest, entries) = delimited(
        terminated(tag("("), multispace0),
        separated_list0(terminated(tag(","), multispace0), terminated(entry, multispace0)),
        terminated(tag(")"), multispace0),
    )
    .parse(s)?;
    let externs = entries
        .into_iter()
        .map(|(t, _, name)| (t, Some(name.fragment().to_string())))
        .collect();
    Ok((rest, externs))
}

/// `@extern(r = "...", rust = "...") name: T;`: a body-less external with one
/// implementation per target.
fn signature_extern_targets(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, (at, externs, (name, h), _, typ, _)) = (
        tag("@extern"),
        extern_args,
        alt((variable_recognizer, custom_operators)),
        terminated(tag(":"), multispace0),
        ltype,
        terminated(tag(";"), multispace0),
    )
        .parse(s)?;
    let var = Var::from_name(&name).set_help_data(h).set_type(typ.clone());
    Ok((
        rest,
        vec![Lang::Signature {
            identifier: var,
            target_type: typ,
            help_data: at.into(),
            externs,
        }],
    ))
}

/// `@extern(rust = "...")` in front of a `let`: externals for some targets, the
/// TypR body for the others.
fn extern_attribute(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, (at, externs, _)) = (
        tag("@extern"),
        extern_args,
        nom::combinator::peek(alt((tag("let"), tag("@pub"), tag("@export"), tag("@testable")))),
    )
        .parse(s)?;
    Ok((
        rest,
        vec![Lang::Attribute {
            attr: TargetAttr::Extern(externs),
            help_data: at.into(),
        }],
    ))
}

/// `@target(r, rust)`: the declared upper bound on a definition's availability.
fn target_attribute(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, (at, targets)) = (
        tag("@target"),
        delimited(
            terminated(tag("("), multispace0),
            separated_list0(terminated(tag(","), multispace0), terminated(target_name, multispace0)),
            terminated(tag(")"), multispace0),
        ),
    )
        .parse(s)?;
    Ok((
        rest,
        vec![Lang::Attribute {
            attr: TargetAttr::Only(targets.into_iter().collect()),
            help_data: at.into(),
        }],
    ))
}

pub fn signature(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = signature_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn signature_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    alt((
        signature_extern,
        signature_extern_targets,
        signature_extern_r_name,
        extern_attribute,
        target_attribute,
        signature_opaque,
        signature_variable,
    ))
    .parse(s)
}

fn for_loop(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = for_loop_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn for_loop_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("for"), multispace0),
        terminated(tag("("), multispace0),
        terminated(variable_exp, multispace0),
        terminated(tag("in"), multispace0),
        terminated(single_element, multispace0),
        terminated(tag(")"), multispace0),
        scope,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_for, _op, (var_str, _h), _in, iterator, _cl, scop, _semi))) => Ok((
            s,
            vec![Lang::ForLoop {
                identifier: Var::from_name(&var_str),
                expression: Box::new(iterator),
                body: Box::new(scop),
                help_data: _for.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn while_loop(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = while_loop_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn while_loop_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("while"), multispace0),
        terminated(tag("("), multispace0),
        terminated(single_element, multispace0),
        terminated(tag(")"), multispace0),
        scope,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_while, _op, condition, _cl, scop, _semi))) => Ok((
            s,
            vec![Lang::WhileLoop {
                condition: Box::new(condition),
                body: Box::new(scop),
                help_data: _while.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn loop_loop(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = loop_loop_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn loop_loop_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        terminated(tag("loop"), multispace0),
        scope,
        terminated(tag(";"), multispace0),
    )
        .parse(s);
    match res {
        Ok((s, (_loop, scop, _semi))) => Ok((
            s,
            vec![Lang::Loop {
                body: Box::new(scop),
                help_data: _loop.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

fn test_block(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = test_block_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

fn test_block_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (terminated(tag("Test"), multispace0), scope).parse(s);
    //parse_block).parse(s);

    match res {
        Ok((s, (tst, body))) => Ok((
            s,
            vec![Lang::TestBlock {
                value: Box::new(body),
                help_data: tst.into(),
            }],
        )),
        Err(r) => Err(r),
    }
}

// main
pub fn base_parse(s: Span) -> IResult<Span, Vec<Lang>> {
    let (rest, mut v) = base_parse_impl(s)?;
    let end = rest.location_offset();
    v.iter_mut().for_each(|lang| lang.set_help_data_end(end));
    Ok((rest, v))
}

/// `embed State<T>::*;` or `embed State<T>::{a, b};` (state method lifting).
fn embed_state_directive(s: Span) -> IResult<Span, Vec<Lang>> {
    let (s, keyword) = terminated(tag("embed"), multispace1).parse(s)?;
    // Not `ltype`, which reads the `::` that follows as a type operator.
    let (s, (name, _)) = terminated(path_segment, multispace0).parse(s)?;
    let (s, _) = terminated(tag("<"), multispace0).parse(s)?;
    let (s, inner) = terminated(ltype, multispace0).parse(s)?;
    let (s, _) = terminated(tag(">"), multispace0).parse(s)?;
    let (s, _) = terminated(tag("::"), multispace0).parse(s)?;
    let target = Type::Alias(name, vec![inner], false, keyword.clone().into());
    let (s, methods) = alt((
        map(terminated(tag("*"), multispace0), |_| None),
        map(
            delimited(
                terminated(tag("{"), multispace0),
                many1(terminated(
                    terminated(path_segment, multispace0),
                    opt(terminated(tag(","), multispace0)),
                )),
                terminated(tag("}"), multispace0),
            ),
            |names| Some(names.into_iter().map(|(name, _)| name).collect::<Vec<_>>()),
        ),
    ))
    .parse(s)?;
    let (s, _) = opt(terminated(tag(";"), multispace0)).parse(s)?;
    let mut lang = Lang::StateLift {
        target,
        methods,
        help_data: keyword.into(),
    };
    lang.set_help_data_end(s.location_offset());
    Ok((s, vec![lang]))
}

fn base_parse_impl(s: Span) -> IResult<Span, Vec<Lang>> {
    let res = (
        opt(multispace0),
        many0(alt((
            alt((
                library,
                break_exp,
                next_exp,
                use_exp,
                test_block,
                while_loop,
                loop_loop,
                for_loop,
                import_from_exp,
                signature,
                tests,
                import_module,
                use_module_directive,
                embed_state_directive,
                import_type,
            )),
            alt((
                import_var,
                mod_imp,
                comment,
                wrong_comment,
                typeconstructor_exp,
                single_letter_type_name_exp,
                type_exp,
                type_instead_of_let_exp,
                opaque_exp,
                let_tuple_exp,
                let_exp,
                module,
                assign,
                return_stmt,
                implicit_mutate,
                stmt_exp,
            )),
        ))),
        opt(parse_elements),
    )
        .parse(s);
    match res {
        // Case 1: nothing → empty vec (truly empty, distinct from `...`)
        Ok((s, (_, v, None))) if v.is_empty() => Ok((s, vec![])),
        // Case 2: no statements, one trailing expression (no ";") → return it directly
        Ok((s, (_, v, Some(expr)))) if v.is_empty() => Ok((s, vec![expr])),
        // Case 3: one or more statements + optional trailing expression
        Ok((s, (_, v, trailing))) => {
            let mut result: Vec<Lang> = v.into_iter().flatten().collect();
            if let Some(expr) = trailing {
                result.push(expr);
            }
            Ok((s, result))
        }
        Err(r) => Err(r),
    }
}

/// Parse source code and return a ParseResult containing the AST and any syntax errors
///
/// This function collects syntax errors instead of panicking, allowing the caller
/// to handle errors appropriately (e.g., display all errors, continue with partial AST)
pub fn parse(s: Span) -> ParseResult {
    let res = base_parse(s.clone());
    match res {
        Ok((remaining, v)) => {
            if !remaining.fragment().is_empty() {
                let element = remaining.fragment().lines().next().unwrap_or("").trim().to_string();
                let line = remaining.location_line();
                let help_data = HelpData::from(remaining);
                push_parse_error(SyntaxError::UnknownElement {
                    element,
                    line,
                    help_data,
                });
            }
            ParseResult::new(Lang::Lines {
                value: v.clone(),
                help_data: v.into(),
            })
        }
        Err(_) => panic!("Can't parse string {}", s),
    }
}

/// Parse source code and return just the Lang AST (legacy behavior)
///
/// This function is kept for backwards compatibility. It returns the AST directly
/// and will panic if parsing fails completely.
pub fn parse_legacy(s: Span) -> Lang {
    parse(s).ast
}

pub fn parse2(s: Span) -> Result<Lang, String> {
    let res = base_parse(s.clone());
    // Drain any parse errors collected during parsing (e.g. ForgottenSemicolon, FunctionTypeSyntax)
    let _ = take_parse_errors();
    match res {
        Ok((_, v)) => Ok(v[0].clone()),
        Err(_) => Err(format!("Can't parse string {}", s)),
    }
}

/// Parse source code from a string with a filename for error reporting
///
/// This is the main entry point for parsing source code in the public API.
/// It registers the source for error display and returns the AST.
pub fn parse_from_string(source: &str, filename: &str) -> Lang {
    use crate::components::error_message::help_data::register_source;

    // Register source for error display
    register_source(filename, source);

    // Create a span with the filename as extra data
    let span: Span = LocatedSpan::new_extra(source, filename.to_string());

    // Parse and return the AST
    parse(span).ast
}

/// Parse source code from a string with a filename, returning full ParseResult
pub fn parse_from_string_with_errors(source: &str, filename: &str) -> ParseResult {
    use crate::components::error_message::help_data::register_source;

    // Register source for error display
    register_source(filename, source);

    // Create a span with the filename as extra data
    let span: Span = LocatedSpan::new_extra(source, filename.to_string());

    // Parse and return full result
    parse(span)
}

// main test
#[cfg(test)]
mod tesus {
    use super::*;

    #[test]
    fn test_semicolon1() {
        let res = parse("let a <- 5".into());
        // This should now collect a ForgottenSemicolon error
        assert!(res.has_errors(), "Missing semicolon should produce a syntax error");
        assert_eq!(res.errors.len(), 1, "Should have exactly one error");
        match &res.errors[0] {
            SyntaxError::ForgottenSemicolon(_) => (),
            _ => panic!("Expected ForgottenSemicolon error"),
        }
    }

    #[test]
    fn test_semicolon_standalone_exp() {
        let res = parse("f(x)".into());
        // Case 2: a single expression without ";" is valid — no error
        assert!(
            !res.has_errors(),
            "A standalone expression without semicolon is valid (case 2)"
        );
    }

    #[test]
    fn test_semicolon_assign() {
        let res = parse("a <- 12".into());
        assert!(
            res.has_errors(),
            "An assign expression without semicolon should produce a syntax error"
        );
        match &res.errors[0] {
            SyntaxError::ForgottenSemicolon(_) => (),
            _ => panic!("Expected ForgottenSemicolon error"),
        }
    }

    #[test]
    fn test_assign1() {
        let res = assign("a <- 12;".into()).unwrap().1;
        assert_eq!(
            "Assign",
            res[0].simple_print(),
            "The expression 'a <- 12;' should be identified as an assignation"
        );
    }

    // ==================== Let vs Type Alias Tests ====================

    #[test]
    fn test_let_instead_of_type() {
        let res = parse("let MyType <- int;".into());
        assert!(res.has_errors(), "let with PascalCase should produce a syntax error");
        assert_eq!(res.errors.len(), 1, "Should have exactly one error");
        match &res.errors[0] {
            SyntaxError::LetInsteadOfType { name, .. } => {
                assert_eq!(name, "MyType", "Error should reference the type name");
            }
            _ => panic!("Expected LetInsteadOfType error"),
        }
    }

    #[test]
    fn test_let_instead_of_type_with_pub() {
        let res = parse("@pub let MyAlias <- num;".into());
        assert!(
            res.has_errors(),
            "@pub let with PascalCase should produce a syntax error"
        );
        assert!(res
            .errors
            .iter()
            .any(|e| matches!(e, SyntaxError::LetInsteadOfType { .. })));
    }

    #[test]
    fn test_let_with_lowercase_is_fine() {
        let res = parse("let my_var <- 42;".into());
        assert!(
            !res.has_errors(),
            "let with snake_case should not produce a syntax error"
        );
    }

    #[test]
    fn test_type_instead_of_let() {
        let res = parse("type my_var <- 42;".into());
        assert!(res.has_errors(), "type with snake_case should produce a syntax error");
        assert_eq!(res.errors.len(), 1, "Should have exactly one error");
        match &res.errors[0] {
            SyntaxError::TypeInsteadOfLet { name, .. } => {
                assert_eq!(name, "my_var", "Error should reference the variable name");
            }
            _ => panic!("Expected TypeInsteadOfLet error"),
        }
    }

    #[test]
    fn test_type_instead_of_let_with_pub() {
        let res = parse("@pub type my_binding <- num;".into());
        assert!(
            res.has_errors(),
            "@pub type with snake_case should produce a syntax error"
        );
        assert!(res
            .errors
            .iter()
            .any(|e| matches!(e, SyntaxError::TypeInsteadOfLet { .. })));
    }

    #[test]
    fn test_type_with_pascalcase_is_fine() {
        let res = parse("type MyAlias <- int;".into());
        assert!(
            !res.has_errors(),
            "type with PascalCase should not produce a syntax error"
        );
    }

    // ============= Single-Letter Type Alias Name Tests (P2) =============

    #[test]
    fn test_single_letter_type_name_is_an_error() {
        let res = parse("type A <- int;".into());
        assert!(
            res.has_errors(),
            "single uppercase letter alias name should produce a syntax error"
        );
        match &res.errors[0] {
            SyntaxError::SingleLetterTypeName { name, .. } => {
                assert_eq!(name, "A");
            }
            other => panic!("Expected SingleLetterTypeName error, got {:?}", other),
        }
        // Unlike the pre-fix bug, the statement is no longer silently dropped —
        // it recovers a full Lang::Alias.
        match &res.ast {
            Lang::Lines { value, .. } => {
                assert_eq!(value.len(), 1);
                assert!(matches!(value[0], Lang::Alias { .. }));
            }
            other => panic!("Expected Lang::Lines, got {:?}", other),
        }
    }

    #[test]
    fn test_single_letter_opaque_name_is_an_error() {
        let res = parse("opaque Z <- num;".into());
        assert!(
            res.has_errors(),
            "single uppercase letter opaque name should produce a syntax error"
        );
        match &res.errors[0] {
            SyntaxError::SingleLetterTypeName { name, .. } => {
                assert_eq!(name, "Z");
            }
            other => panic!("Expected SingleLetterTypeName error, got {:?}", other),
        }
    }

    #[test]
    fn test_single_letter_type_name_with_pub() {
        let res = parse("@pub type T <- int;".into());
        assert!(
            res.has_errors(),
            "@pub single-letter alias name should still produce a syntax error"
        );
        assert!(res
            .errors
            .iter()
            .any(|e| matches!(e, SyntaxError::SingleLetterTypeName { .. })));
    }

    #[test]
    fn test_two_letter_type_name_is_fine() {
        let res = parse("type Ab <- int;".into());
        assert!(
            !res.has_errors(),
            "a two-letter alias name should not produce a syntax error"
        );
    }

    // ========= Keyword Positional Record/Tuple Tests (P3) =========

    fn extract_let_expression(ast: &Lang) -> &Lang {
        match ast {
            Lang::Lines { value, .. } => match &value[0] {
                Lang::Let { expression, .. } => expression,
                other => panic!("Expected Lang::Let, got {:?}", other),
            },
            other => panic!("Expected Lang::Lines, got {:?}", other),
        }
    }

    #[test]
    fn test_list_brace_positional_is_an_error() {
        let res = parse("let x <- list{1, 2, 3};".into());
        assert!(
            res.has_errors(),
            "list{{...}} with positional elements should produce a syntax error"
        );
        match &res.errors[0] {
            SyntaxError::KeywordRecordPositionalElements { keyword, .. } => {
                assert_eq!(keyword, "list");
            }
            other => panic!("Expected KeywordRecordPositionalElements error, got {:?}", other),
        }
        // Recovers a full Lang::Tuple — nothing lost from the AST.
        match extract_let_expression(&res.ast) {
            Lang::Tuple { value, .. } => assert_eq!(value.len(), 3),
            other => panic!("Expected Lang::Tuple, got {:?}", other),
        }
    }

    #[test]
    fn test_record_brace_positional_is_an_error() {
        let res = parse("let x <- record{1, 2, 3};".into());
        assert!(
            res.has_errors(),
            "record{{...}} with positional elements should produce a syntax error"
        );
        match &res.errors[0] {
            SyntaxError::KeywordRecordPositionalElements { keyword, .. } => {
                assert_eq!(keyword, "record");
            }
            other => panic!("Expected KeywordRecordPositionalElements error, got {:?}", other),
        }
        match extract_let_expression(&res.ast) {
            Lang::Tuple { value, .. } => assert_eq!(value.len(), 3),
            other => panic!("Expected Lang::Tuple, got {:?}", other),
        }
    }

    #[test]
    fn test_object_brace_positional_is_an_error() {
        let res = parse("let x <- object{1, 2, 3};".into());
        assert!(
            res.has_errors(),
            "object{{...}} with positional elements should produce a syntax error"
        );
        match &res.errors[0] {
            SyntaxError::KeywordRecordPositionalElements { keyword, .. } => {
                assert_eq!(keyword, "object");
            }
            other => panic!("Expected KeywordRecordPositionalElements error, got {:?}", other),
        }
        match extract_let_expression(&res.ast) {
            Lang::Tuple { value, .. } => assert_eq!(value.len(), 3),
            other => panic!("Expected Lang::Tuple, got {:?}", other),
        }
    }

    #[test]
    fn test_list_brace_named_fields_still_fine() {
        let res = parse("let x <- list{ a = 1, b = 2 };".into());
        assert!(
            !res.has_errors(),
            "list{{...}} with named fields should keep working (real record literal)"
        );
        match extract_let_expression(&res.ast) {
            Lang::List { value, .. } => assert_eq!(value.len(), 2),
            other => panic!("Expected Lang::List, got {:?}", other),
        }
    }

    #[test]
    fn test_list_paren_positional_still_fine() {
        // `list(...)` (parens) is the long-established positional-tuple syntax
        // and must not be affected by the brace-only P3 restriction.
        let res = parse("let x <- list(1, 2, 3);".into());
        assert!(
            !res.has_errors(),
            "list(...) with positional elements should keep working"
        );
        match extract_let_expression(&res.ast) {
            Lang::Tuple { value, .. } => assert_eq!(value.len(), 3),
            other => panic!("Expected Lang::Tuple, got {:?}", other),
        }
    }

    #[test]
    fn test_colon_brace_positional_still_fine() {
        // `:{...}` is the sanctioned neutral positional-tuple syntax and must
        // keep working unaffected.
        let res = parse("let x <- :{1, 2, 3};".into());
        assert!(
            !res.has_errors(),
            ":{{...}} with positional elements should keep working"
        );
        match extract_let_expression(&res.ast) {
            Lang::Tuple { value, .. } => assert_eq!(value.len(), 3),
            other => panic!("Expected Lang::Tuple, got {:?}", other),
        }
    }

    // ============ Single `=` Comparison Recovery Tests (P7) ============

    #[test]
    fn test_single_equals_in_if_condition_recovers_as_eq() {
        let res = parse("if (a = b) { 1 } else { 0 };".into());
        assert!(
            res.has_errors(),
            "a bare `=` in expression position should produce a syntax warning"
        );
        match &res.errors[0] {
            SyntaxError::SingleEqualsComparison(_) => (),
            other => panic!("Expected SingleEqualsComparison error, got {:?}", other),
        }
        // The statement is fully recovered, not dropped: `a = b` becomes `a == b`.
        match &res.ast {
            Lang::Lines { value, .. } => match &value[0] {
                Lang::If { condition, .. } => match condition.as_ref() {
                    Lang::Operator { operator, .. } => {
                        assert!(matches!(operator, Op::Eq(_)));
                    }
                    other => panic!("Expected Lang::Operator, got {:?}", other),
                },
                other => panic!("Expected Lang::If, got {:?}", other),
            },
            other => panic!("Expected Lang::Lines, got {:?}", other),
        }
    }

    #[test]
    fn test_double_equals_in_if_condition_no_warning() {
        // Regression guard: a real `==` must not be affected by the new
        // recovery — it's already a full operator via `op()`'s `bool_op`.
        let res = parse("if (a == b) { 1 } else { 0 };".into());
        assert!(
            !res.has_errors(),
            "a real `==` comparison should not produce any syntax error"
        );
    }

    #[test]
    fn test_match_arrow_not_affected_by_equals_recovery() {
        // The `=>` match-arm separator must not be mistaken for the bare `=`
        // recovery (guarded by `not(char('>'))` in `single_equals_recovery_token`).
        let res = parse("let x <- 5; match x { _ => 1 };".into());
        assert!(
            !res.has_errors(),
            "match arm `=>` should not trigger SingleEqualsComparison"
        );
    }

    #[test]
    fn test_default_param_equals_not_affected_by_equals_recovery() {
        // Regression guard for the exact conflict that sank the first
        // attempt at this fix (see the `op()` doc comment in operators.rs):
        // default parameter values (`name: T = value`) consume their own
        // `=` before recursing into the value expression, so they must never
        // see the new recovery trigger.
        let res = parse("let greet <- fn(name: char, greeting: char = \"Hello\"): char { greeting };".into());
        assert!(
            !res.has_errors(),
            "default parameter `=` should not trigger SingleEqualsComparison"
        );
    }

    // ==================== Let Tuple Destructuring Tests ====================

    #[test]
    fn test_let_tuple_basic() {
        let res = let_tuple_exp("let :{a, b, c} <- :{1, 2, 3};".into()).unwrap().1;
        // Should produce 4 Let statements: 1 tmp + 3 bindings
        assert_eq!(res.len(), 4, "Should produce 4 Let statements (1 tmp + 3 bindings)");
        for item in &res {
            assert!(
                item.simple_print().starts_with("let"),
                "Each item should be a Let, got: {}",
                item.simple_print()
            );
        }
    }

    #[test]
    fn test_let_tuple_tmp_variable() {
        let res = let_tuple_exp("let :{a, b} <- :{1, 2};".into()).unwrap().1;
        // First Let should bind __tuple_tmp__
        if let Lang::Let { variable: var, .. } = &res[0] {
            if let Lang::Variable { name, .. } = var.as_ref() {
                assert_eq!(name, "__tuple_tmp__");
            } else {
                panic!("Expected Variable in first Let");
            }
        } else {
            panic!("Expected Let");
        }
    }

    #[test]
    fn test_let_tuple_bindings() {
        let res = let_tuple_exp("let :{x, y} <- :{10, 20};".into()).unwrap().1;
        // Second Let should bind 'x' using Dot access
        if let Lang::Let {
            variable: var,
            expression: body,
            ..
        } = &res[1]
        {
            if let Lang::Variable { name, .. } = var.as_ref() {
                assert_eq!(name, "x");
            } else {
                panic!("Expected Variable 'x'");
            }
            assert_eq!(body.simple_print(), "Operator", "Body should be a Dot operator");
        } else {
            panic!("Expected Let");
        }
        // Third Let should bind 'y'
        if let Lang::Let { variable: var, .. } = &res[2] {
            if let Lang::Variable { name, .. } = var.as_ref() {
                assert_eq!(name, "y");
            } else {
                panic!("Expected Variable 'y'");
            }
        } else {
            panic!("Expected Let");
        }
    }

    #[test]
    fn test_let_tuple_wildcard() {
        let res = let_tuple_exp("let :{a, _, c} <- :{1, 2, 3};".into()).unwrap().1;
        // Should produce 3 Let statements: 1 tmp + 2 bindings (wildcard skipped)
        assert_eq!(res.len(), 3, "Should produce 3 Let statements (wildcard skipped)");
        // Second Let should bind 'a'
        if let Lang::Let { variable: var, .. } = &res[1] {
            if let Lang::Variable { name, .. } = var.as_ref() {
                assert_eq!(name, "a");
            } else {
                panic!("Expected Variable 'a'");
            }
        } else {
            panic!("Expected Let");
        }
        // Third Let should bind 'c'
        if let Lang::Let { variable: var, .. } = &res[2] {
            if let Lang::Variable { name, .. } = var.as_ref() {
                assert_eq!(name, "c");
            } else {
                panic!("Expected Variable 'c'");
            }
        } else {
            panic!("Expected Let");
        }
    }

    #[test]
    fn test_hidden_names_dot_and_double_underscore_are_one_binding() {
        let _ = take_parse_errors();
        for (src, name) in [("let .cache <- 1;", ".cache"), ("let __cache <- 1;", ".cache")] {
            let le = let_exp(src.into()).unwrap().1;
            match &le[0] {
                Lang::Let { variable, .. } => {
                    assert_eq!(Var::from_language((**variable).clone()).unwrap().get_name(), name)
                }
                other => panic!("Expected Let, got {:?}", other),
            }
        }
        assert!(take_parse_errors().is_empty());
    }

    #[test]
    fn test_extern_with_r_name_suggests_the_attribute_form() {
        for (src, written, suggestion) in [
            (
                "@extern base::Sys.sleep: (time: num) -> null;",
                "Sys.sleep",
                "@extern(r = \"base::Sys.sleep\") sys_sleep: (time: num) -> null;",
            ),
            (
                "@extern Sys.getenv: (x: char) -> char;",
                "Sys.getenv",
                "@extern(r = \"Sys.getenv\") sys_getenv: (x: char) -> char;",
            ),
        ] {
            let _ = take_parse_errors();
            let parsed = signature(src.into()).unwrap();
            assert!(parsed.1.is_empty(), "{src}: the bad signature is consumed whole");
            let errors = take_parse_errors();
            match errors.as_slice() {
                [SyntaxError::ExternRName {
                    written: w,
                    suggestion: s,
                    ..
                }] => {
                    assert_eq!((w.as_str(), s.as_str()), (written, suggestion), "{src}");
                }
                other => panic!("{src}: {other:?}"),
            }
        }
        // Valid forms are untouched.
        for src in [
            "@extern stats::sd: (x: [Any, num]) -> num;",
            "@extern(r = \"Sys.sleep\") sys_sleep: (time: num) -> null;",
        ] {
            let _ = take_parse_errors();
            let _ = signature(src.into()).unwrap();
            assert!(take_parse_errors().is_empty(), "{src}");
        }
    }

    #[test]
    fn test_pub_or_export_hidden_name_is_error() {
        for src in ["@pub let .cache <- 1;", "@export let __cache <- 1;"] {
            let _ = take_parse_errors();
            let _ = let_exp(src.into()).unwrap();
            let errors = take_parse_errors();
            assert!(
                matches!(errors.as_slice(), [SyntaxError::PublicHiddenName { .. }]),
                "{src}: {errors:?}"
            );
        }
        let _ = take_parse_errors();
        let _ = let_exp("@testable let .cache <- 1;".into()).unwrap();
        assert!(
            take_parse_errors().is_empty(),
            "@testable stays allowed on a hidden name"
        );
    }

    #[test]
    fn test_hidden_name_after_dot_operator_is_reported_once() {
        let _ = take_parse_errors();
        let _ = base_parse("x..twice();".into()).unwrap();
        let errors = take_parse_errors();
        assert!(
            matches!(errors.as_slice(), [SyntaxError::HiddenNameAfterDot(_)]),
            "{errors:?}"
        );
        for ok in ["x.__twice();", "x |> .twice();", "r$.a;", "x.Some;"] {
            let _ = base_parse(ok.into()).unwrap();
            assert!(take_parse_errors().is_empty(), "{ok} must not be reported");
        }
    }

    #[test]
    fn test_let_tuple_under_binding_is_arity_error() {
        let _ = take_parse_errors();
        let _ = let_tuple_exp("let :{a, b} <- :{1, 2, 3};".into()).unwrap().1;
        let errors = take_parse_errors();
        assert_eq!(errors.len(), 1, "under-binding must raise exactly one error");
        match &errors[0] {
            SyntaxError::TupleDestructureArityMismatch { expected, found, .. } => {
                assert_eq!(*expected, 2);
                assert_eq!(*found, 3);
            }
            other => panic!("Expected TupleDestructureArityMismatch, got {:?}", other),
        }
    }

    #[test]
    fn test_let_tuple_over_binding_is_arity_error() {
        let _ = take_parse_errors();
        let _ = let_tuple_exp("let :{a, b, c, d} <- :{1, 2, 3};".into()).unwrap().1;
        let errors = take_parse_errors();
        assert_eq!(errors.len(), 1, "over-binding must raise exactly one error");
        match &errors[0] {
            SyntaxError::TupleDestructureArityMismatch { expected, found, .. } => {
                assert_eq!(*expected, 4);
                assert_eq!(*found, 3);
            }
            other => panic!("Expected TupleDestructureArityMismatch, got {:?}", other),
        }
    }

    #[test]
    fn test_let_tuple_matching_arity_no_error() {
        let _ = take_parse_errors();
        let _ = let_tuple_exp("let :{a, b, c} <- :{1, 2, 3};".into()).unwrap().1;
        let errors = take_parse_errors();
        assert!(errors.is_empty(), "matching arity must not raise an error");
    }

    #[test]
    fn test_let_tuple_wildcard_counts_toward_arity() {
        let _ = take_parse_errors();
        let _ = let_tuple_exp("let :{a, _} <- :{1, 2, 3};".into()).unwrap().1;
        let errors = take_parse_errors();
        assert_eq!(
            errors.len(),
            1,
            "`_` still occupies a slot, so this is a 2-vs-3 mismatch"
        );
    }

    #[test]
    fn test_let_tuple_dynamic_source_no_arity_check() {
        // Source is not a syntactic tuple literal (a function call) — arity is
        // unknown at parse time, so no error should be raised here.
        let _ = take_parse_errors();
        let _ = let_tuple_exp("let :{a, b} <- get_pair();".into()).unwrap().1;
        let errors = take_parse_errors();
        assert!(
            errors.is_empty(),
            "dynamic (non-literal) tuple source must not be flagged at parse time"
        );
    }

    #[test]
    fn test_let_tuple_arity_mismatch_full_parse_has_errors() {
        let res = parse("let :{a, b} <- :{1, 2, 3};".into());
        assert!(
            res.has_errors(),
            "arity mismatch should surface through the full parse() entry point"
        );
    }

    #[test]
    fn test_let_tuple_in_full_parse() {
        let res = parse("let :{a, b, c} <- :{1, 2, 3};".into());
        assert!(!res.has_errors(), "Let tuple destructuring should parse without errors");
    }

    #[test]
    fn test_let_tuple_with_equals() {
        let res = let_tuple_exp("let :{a, b} = :{1, 2};".into()).unwrap().1;
        assert_eq!(res.len(), 3, "Should work with '=' operator too");
    }

    #[test]
    fn test_let_tuple_type_check() {
        use crate::components::context::Context;
        use crate::processes::type_checking::typing;
        use crate::utils::builder;

        let ast = parse("let :{a, b, c} <- :{1, 2, 3};".into()).ast;
        let context = Context::empty();
        let tc = typing(&context, &ast);

        // After type-checking, 'a', 'b', 'c' should be in the context as integers
        let ty_a = tc
            .context
            .get_type_from_existing_variable(crate::components::language::var::Var::from_name("a"));
        let ty_b = tc
            .context
            .get_type_from_existing_variable(crate::components::language::var::Var::from_name("b"));
        let ty_c = tc
            .context
            .get_type_from_existing_variable(crate::components::language::var::Var::from_name("c"));

        assert_eq!(ty_a, builder::integer_type(1), "Variable 'a' should be Integer(1)");
        assert_eq!(ty_b, builder::integer_type(2), "Variable 'b' should be Integer(2)");
        assert_eq!(ty_c, builder::integer_type(3), "Variable 'c' should be Integer(3)");
    }

    #[test]
    fn test_let_tuple_type_check_mixed_types() {
        use crate::components::context::Context;
        use crate::processes::type_checking::typing;
        use crate::utils::builder;

        let ast = parse("let :{x, y} <- :{1, 'hello'};".into()).ast;
        let context = Context::empty();
        let tc = typing(&context, &ast);

        let ty_x = tc
            .context
            .get_type_from_existing_variable(crate::components::language::var::Var::from_name("x"));
        let ty_y = tc
            .context
            .get_type_from_existing_variable(crate::components::language::var::Var::from_name("y"));

        assert_eq!(ty_x, builder::integer_type(1), "Variable 'x' should be Integer(1)");
        assert_eq!(
            ty_y,
            builder::character_type("hello"),
            "Variable 'y' should be Character('hello')"
        );
    }

    #[test]
    fn test_fn_function_type_syntax_error() {
        let res = parse("let f: fn(a: int) -> int <- fn(x: int): int { x };".into());
        assert!(
            res.has_errors(),
            "Using 'fn(...)' in type position should produce a syntax error"
        );
        let fn_type_error = res
            .errors
            .iter()
            .any(|e| matches!(e, SyntaxError::FunctionTypeSyntax(_)));
        assert!(
            fn_type_error,
            "Expected FunctionTypeSyntax error, got: {:?}",
            res.errors
        );
    }

    #[test]
    fn test_use_wildcard_parses() {
        use crate::components::language::use_lang::UseSelector;
        let lang = parse2("use Math::*;".into()).expect("parse failed");
        match lang {
            Lang::UseModule {
                module_path, selector, ..
            } => {
                assert_eq!(module_path, vec!["Math".to_string()]);
                assert_eq!(selector, UseSelector::Wildcard);
            }
            other => panic!("Expected UseModule, got {:?}", other),
        }
    }

    #[test]
    fn test_use_items_parses() {
        use crate::components::language::use_lang::{UseItem, UseSelector};
        let lang = parse2("use Math::{pi, sin as s};".into()).expect("parse failed");
        match lang {
            Lang::UseModule {
                module_path, selector, ..
            } => {
                assert_eq!(module_path, vec!["Math".to_string()]);
                assert_eq!(
                    selector,
                    UseSelector::Items(vec![
                        UseItem {
                            name: "pi".to_string(),
                            alias: None
                        },
                        UseItem {
                            name: "sin".to_string(),
                            alias: Some("s".to_string())
                        },
                    ])
                );
            }
            other => panic!("Expected UseModule, got {:?}", other),
        }
    }

    #[test]
    fn test_use_nested_path_parses() {
        use crate::components::language::use_lang::UseSelector;
        let lang = parse2("use Aa::Bb::Cc::*;".into()).expect("parse failed");
        match lang {
            Lang::UseModule {
                module_path, selector, ..
            } => {
                assert_eq!(module_path, vec!["Aa".to_string(), "Bb".to_string(), "Cc".to_string()]);
                assert_eq!(selector, UseSelector::Wildcard);
            }
            other => panic!("Expected UseModule, got {:?}", other),
        }
    }

    #[test]
    fn test_assign_list_field() {
        let res = assign("d$c$x <- 1;".into()).unwrap().1;
        match &res[0] {
            Lang::Assign { identifier, .. } => match identifier.as_ref() {
                Lang::Operator {
                    operator: Op::Dollar(_),
                    rhs: receiver,
                    lhs: field,
                    ..
                } => {
                    assert!(matches!(field.as_ref(), Lang::Variable { name, .. } if name == "x"));
                    assert!(matches!(
                        receiver.as_ref(),
                        Lang::Operator {
                            operator: Op::Dollar(_),
                            ..
                        }
                    ));
                }
                other => panic!("Expected a `$` target, got {:?}", other),
            },
            other => panic!("Expected Assign, got {:?}", other),
        }
    }

    #[test]
    fn test_implicit_mutate_simple_variable() {
        let res = implicit_mutate("x!;".into()).unwrap().1;
        assert_eq!(res.len(), 1);
        match &res[0] {
            Lang::Assign {
                identifier, expression, ..
            } => {
                assert!(matches!(identifier.as_ref(), Lang::Variable { .. }));
                assert!(matches!(expression.as_ref(), Lang::Variable { .. }));
            }
            other => panic!("Expected Assign, got {:?}", other),
        }
    }

    #[test]
    fn test_implicit_mutate_pipeline() {
        let res = implicit_mutate("x |> f()!;".into()).unwrap().1;
        assert_eq!(res.len(), 1);
        match &res[0] {
            Lang::Assign {
                identifier, expression, ..
            } => {
                assert!(matches!(identifier.as_ref(), Lang::Variable { .. }));
                assert!(matches!(expression.as_ref(), Lang::Operator { .. }));
            }
            other => panic!("Expected Assign, got {:?}", other),
        }
    }

    #[test]
    fn test_implicit_mutate_ufc() {
        let res = implicit_mutate("obj.method()!;".into()).unwrap().1;
        assert_eq!(res.len(), 1);
        match &res[0] {
            Lang::Assign { identifier, .. } => match identifier.as_ref() {
                Lang::Variable { name, .. } => assert_eq!(name, "obj"),
                other => panic!("Expected Variable identifier, got {:?}", other),
            },
            other => panic!("Expected Assign, got {:?}", other),
        }
    }

    #[test]
    fn test_implicit_mutate_pipeline_chained() {
        let res = implicit_mutate("x |> f() |> g()!;".into()).unwrap().1;
        assert_eq!(res.len(), 1);
        match &res[0] {
            Lang::Assign { identifier, .. } => match identifier.as_ref() {
                Lang::Variable { name, .. } => assert_eq!(name, "x"),
                other => panic!("Expected Variable identifier, got {:?}", other),
            },
            other => panic!("Expected Assign, got {:?}", other),
        }
    }

    #[test]
    fn test_implicit_mutate_ufc_pipeline() {
        let res = implicit_mutate("shape.scale(2) |> rotate(90)!;".into()).unwrap().1;
        assert_eq!(res.len(), 1);
        match &res[0] {
            Lang::Assign { identifier, .. } => match identifier.as_ref() {
                Lang::Variable { name, .. } => assert_eq!(name, "shape"),
                other => panic!("Expected Variable identifier, got {:?}", other),
            },
            other => panic!("Expected Assign, got {:?}", other),
        }
    }

    #[test]
    fn test_implicit_mutate_invalid_literal_fails() {
        // 3!; — literal, not assignable: parser should fail (return Err)
        let res = implicit_mutate("3!;".into());
        assert!(res.is_err(), "Literal mutation should fail to parse");
    }

    // A1 (audit_type_checking.md): `head_lang` only accepts `Lang::Variable`
    // or a `Dot`/`Pipe` chain terminating in one, so `Lang::Assign::identifier`
    // is guaranteed to always be a `Lang::Variable` by construction — the
    // silent fallback in `eval()`'s `Lang::Assign` arm (`Var::from_language`
    // failing) is unreachable dead code, not a live gap. These two cases —
    // `$` field access and array indexing — are the ones the audit called
    // out as *not* reducible to a plain variable target.
    #[test]
    fn test_implicit_mutate_dollar_target_fails() {
        // p$x!; — `Dollar` isn't one of `head_lang`'s accepted chain links.
        let res = implicit_mutate("p$x!;".into());
        assert!(
            res.is_err(),
            "Mutating a `$`-field target should fail to parse, not silently drop"
        );
    }

    #[test]
    fn test_implicit_mutate_array_indexing_target_fails() {
        // v[1]!; — indexing isn't a `head_lang`-accepted chain link either.
        let res = implicit_mutate("v[1]!;".into());
        assert!(
            res.is_err(),
            "Mutating an indexed target should fail to parse, not silently drop"
        );
    }
}
