+++
title = "Native comparisons (expect_equal…) clash with TypR classes: a general solution is still needed"
status = "accepted"
date = "2026-12-02"
tags = ["testing", "transpiler", "type-system"]
docs = ["crates/typr-cli/configs/src/std.R", "cases/0148-test-file-binds-non-method-members/expect.md", "rfcs/0033-erasure-at-the-native-boundary.md"]
+++

## Context

Observed in framr on 2026-12-02 (`TypR/coords.ty`):

```typr
let center <- default();          # Coords
center.move(right).move(up).expect_equal([1, 1]);
```

The type checker accepts the call, because `expect_equal: (T, T) -> Empty` unifies `T` with `Coords` and `[1, 1]` is compatible. At runtime, `testthat::expect_equal` nevertheless fails:

```
target is Coords, current is numeric
Attributes: < Modes: list, NULL >
```

On the left is a value carrying the TypR class chain (`c("Coords", "Array16", "Array0", …)`, set by `as.Coords`). On the right is a literal that only has the class of its atom (`Integer`). `expect_equal.default` (`std.R`) delegates directly to `testthat::expect_equal(a, ...)`, which also compares attributes.

The problem goes beyond `expect_equal`. Any native R function that inspects the attributes or class of a TypR value can run into it: `identical`, `all.equal`, `expect_identical`, `%in%`, `match`, `unique`, `setequal`, serialization, `list`/environment key comparisons… Static typing already guarantees type equality, but the runtime representation does not reflect it: two values of the same TypR type can have different R classes, depending on whether they went through a constructor or a validator.

## Decision

Adopted: `rfcs/0033-erasure-at-the-native-boundary.md`. In TypR, values keep their S3 classes; when a value leaves TypR for an R function (`@extern`, `@importFrom`, untyped R, `.default` forwarders in `std.R`), TypR-specific classes are removed by `erase()`, and what comes back is re-labelled with its static type. The rule attaches to the R function call, not to a list of functions: a user wrapper around `identical` is covered. The type checker does not change. This decision therefore adopts a variant of option 1, applied to every native call (RFC rules 1 to 4), and rules out options 2, 3 and 4 (see the RFC, "Rationale").

Implemented on `develop` (unreleased): rules 1 to 3 in the transpiler, rule 4 in `std.R`, cases 0149 to 0152 frozen.

## Alternatives considered

1. **Strip TypR typing before each affected native function** (`to_native` on the arguments, as `cat.default` already does). It is simple, but it must be applied function by function and the list must be maintained. It also loses classes at runtime, even though the type checker has already verified them.
2. **Have the transpiler convert to the unified static type.** When a generic signature `(T, T)` is instantiated with a named alias, each argument whose static type is only compatible is wrapped in `as.<Alias>(...)` (for example `expect_equal(x, as.Coords(c(1L, 1L)))`). This is general and consistent with 0034 and 0038, but more invasive: it touches call sites and validator cost.
3. **Normalize the runtime representation.** Every literal compatible with an expected alias goes through its constructor as soon as it is bound or passed as an argument. This amounts to option 2, applied everywhere and not only to generics.
4. **Change nothing in the compiler.** The user writes the constructor (`Coords([1, 1])`), which is not possible as a call today. This hands the user a recurring trap.

## Consequences

In the meantime, tests that compare a value of an alias type with a literal fail at runtime despite correct typing. The `cases/0148-…` case deliberately avoids `expect_equal` for this reason.

This entry is reopened (moving to `accepted` with the adopted option) as soon as a second example appears outside the tests, or before stabilizing the `std` test API.

## Revisions

- 2026-12-02: Status proposed -> accepted: Adopted: RFC-0033 (erasure at the native boundary). Rules 1 to 4 implemented on develop, cases 0149-0152 frozen.
- 2026-12-02: Link to the adopted RFC
- 2027-01-01: Reopened with the maintainer's agreement, together with RFC-0033. The rule that values keep their TypR classes inside TypR is under review: classes on primitives and transparent aliases survive arithmetic with a wrong meaning (case 0314), clash with R methods (case 0316), and leave a bare identical() unerased (case 0317). Direction to specify in an RFC: primitives and transparent aliases are bare R values, and erase() only concerns values that still carry a class. Until then RFC-0033 stays in force as implemented.
