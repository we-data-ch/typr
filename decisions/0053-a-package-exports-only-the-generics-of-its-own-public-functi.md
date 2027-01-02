+++
title = "A package exports only the generics of its own public functions"
status = "accepted"
date = "2027-01-02"
tags = ["transpiler", "packages"]
docs = ["crates/typr-cli/src/r_name_lint.rs", "decisions/0034-s3-is-generated-not-hand-written.md"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

`generic_functions.R` holds a `UseMethod` stub for every typed name, the standard library included (0034), and every stub carried `#' @export`. Attaching a generated package masked `sum`, `max`, `head`, `factor`, `get`: with 8 functions, 83 names were exported and 38 masked R. The methods behind the stubs were not registered, so `sum(c(1, 2))` failed for the user of the package. A method written for `seq` was attached to the stub, which `base::seq(x)` never looks at. Found while porting `hms` (cases 0184, 0347 to 0356).

## Decision

- A stub is exported when the project exports a method for it, or when it comes from a module. The stubs of the standard library, of private functions and of `@name:` signatures stay internal.
- A top-level `@pub` function is exported like an `@export` one, with every S3 method it is emitted as, `.default` included.
- A public method for an S3 generic of base, stats, utils or methods is also registered on that generic (`S3method(base::seq, "hms")`), and the stub stays internal.
- Exception: a method on a class that R gives to ordinary values (`numeric`, `data.frame`, `default`...) is never registered on a generic of R, because it would change R for the whole session. Its stub is exported, with its `.default`.
- The `Summary` group (`sum`, `max`...) keeps an exported stub: R passes `na.rm` to those methods, and a TypR function does not take it.

## Alternatives considered

- Stop emitting the stubs of the standard library: the code inside the package relies on them. This is the subject of the draft RFC on bare values and static calls.
- Keep the exports and register every prelude method: the package would still mask R.

## Consequences

Inside the package, the stubs still mask R for hand-written R code (cases 0318 and 0319 stay open). A project that defines `scale` on `[num]` still masks `base::scale` when attached, by its own choice.

## User impact

The next `typr build` shortens `NAMESPACE`. Code that reached a standard stub through the package, such as `mypkg::map`, no longer finds it. Private functions are no longer exported; their exported generic had no method and could not be called.

## Revisions

- 2027-01-02: Status proposed -> accepted: Accepted by the maintainer in session
