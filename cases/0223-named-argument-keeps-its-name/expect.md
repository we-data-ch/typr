# A named argument keeps its name

`paste(words, collapse = " ")` was emitted as `paste(words, " ")` at top level and in a `let`: typing a `Lang::KeyValue` returned its value alone, so R took `" "` for one more string to paste. Function bodies were not affected, as they are transpiled from the original expression.

The name is now restored by `restore_argument_names` (`type_checking/function_application.rs`), except when it designates the parameter declared at that very position: the position says it already, and TypR's name may not be R's (`startsWith(a, b)` is `startsWith(x, prefix)` in R).

Calls that go through a `UseMethod` stub have a further rule, see case 0224.

`split`, a compiler intrinsic, ignores the names of its arguments.
