# multiplication-modulo-shadowed-by-usemethod-stub

## What should happen

`*` and `%%` call the base R operators. The program prints `42000`, `4.5`, `23` and
`reached end`, and no `r-name-lint` warning is shown.

## What happened

`generic_functions.R` contained `UseMethod` stubs for `*` and `%%`. They hid the base operators
and had no default method, so the first multiplication or modulo stopped the program. Every
program, even one without these operators, also got two `r-name-lint` warnings.

`not_in_blacklist` (`crates/typr-core/src/utils/standard_library.rs`) strips backticks from the
name before the lookup, but `BLACKLIST` listed these operators only with backticks, so they
never matched.

## Fix

`BLACKLIST` entries are written without backticks.
