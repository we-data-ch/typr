//! Standard library utilities (pure functions)
//!
//! This module contains pure utility functions for working with the standard library.
//! The actual loading of standard library files is done elsewhere.

use crate::components::r#type::vector_type::VecType;
use crate::components::r#type::Type;
use std::collections::HashMap;
use std::collections::HashSet;

const BLACKLIST: [&str; 56] = [
    "test_that",
    "expect_true",
    "expect_false",
    "print",
    "*",
    "-",
    "%%",
    "while",
    "repeat",
    "for",
    "if",
    "function",
    "||",
    "|",
    ">=",
    "<=",
    "<",
    ">",
    "==",
    "=",
    "+",
    "^",
    "&&",
    "&",
    "/",
    "next",
    "break",
    ".POSIXt",
    "source",
    "class",
    "union",
    "c",
    "library",
    "return",
    "list",
    "try",
    "integer",
    "character",
    "logical",
    "UseMethod",
    "sapply",
    "inherits",
    "all",
    "unlist",
    "array",
    "cat",
    "rep",
    "str",
    "oldClass",
    "stop",
    "capture__output",
    "unclass",
    "exists",
    "vector",
    "tags",
    // `split` is a compiler intrinsic that emits `strsplit(..., fixed = TRUE)[[1]]`
    // directly. Emitting a `UseMethod` stub would shadow `base::split`, which
    // dispatches on a factor (e.g. `split(df, df$group)`).
    "split",
];

/// Check if a function name is not in the blacklist of reserved/special functions.
/// Backticks are stripped first, so `BLACKLIST` entries are written without them.
pub fn not_in_blacklist(name: &str) -> bool {
    let hs = BLACKLIST.iter().cloned().collect::<HashSet<&str>>();
    let name = name.trim_matches('`');
    !hs.contains(name)
        && !name.contains("$")
        && !name.contains("~")
        && !name.contains("||")
        && !name.contains("|")
        && !name.contains("&")
        && !name.contains("/")
        && !name.contains("@")
        && !name.contains("{")
        && !name.contains("[[")
        && !name.contains("[")
        && !name.contains("(")
        && !name.contains("!=")
        && !name.contains("!")
        && !name.contains(":::")
        && !name.contains("::")
        && !name.contains(":")
        && !name.contains("-")
        && !name.contains(".POSIXt")
        // An inner dot is an R name (`as.character`); a leading one is a
        // user's hidden `.name`, which gets its generic like any function.
        && !name.trim_start_matches('.').contains(".")
}

/// Validate that vectorization is consistent across arguments
pub fn validate_vectorization(set: HashSet<(i32, VecType, Type)>) -> Option<HashSet<(i32, VecType, Type)>> {
    // Check there is only one type of Vector (ignoring Unknown, which represents scalars)
    let concrete_vec_types: HashSet<_> = set
        .iter()
        .map(|(_, vectyp, _)| vectyp)
        .filter(|v| **v != VecType::Empty)
        .collect();
    if concrete_vec_types.len() <= 1 {
        let mut number_by_type: HashMap<Type, HashSet<i32>> = HashMap::new();

        for (num, _, typ) in &set {
            number_by_type.entry((*typ).clone()).or_default().insert(*num);
        }

        // Check if each type don't have more than two related number
        for numeros in number_by_type.values() {
            if numeros.len() > 2 {
                return None;
            }
        }

        // If there is 2 numbers, must be only 1 or n
        let mut n_option: Option<i32> = None;

        for numeros in number_by_type.values() {
            if numeros.len() == 2 {
                if !numeros.contains(&1) {
                    return None;
                }
                let n = numeros.iter().find(|&&x| x != 1).copied().unwrap();
                if let Some(n_existant) = n_option {
                    if n != n_existant {
                        return None;
                    }
                } else {
                    n_option = Some(n);
                }
            } else if numeros.len() == 1 {
                let num = *numeros.iter().next().unwrap();
                if num != 1 {
                    if let Some(n_existant) = n_option {
                        if num != n_existant {
                            return None;
                        }
                    } else {
                        n_option = Some(num);
                    }
                }
            }
        }

        // Vectorize as soon as at least one argument is an actual array/vec
        // value. Index 0 means an unknown or generic size (`type A <- [int]`,
        // `[#N, int]` — see `Type::get_index`), which is just as liftable as a
        // literal size, so gating on a concrete index > 1 would wrongly keep
        // those (and single-element literals) scalar.
        if set.iter().any(|(_, vectyp, _)| *vectyp != VecType::Empty) {
            Some(set)
        } else {
            None
        }
    } else {
        None
    }
}
