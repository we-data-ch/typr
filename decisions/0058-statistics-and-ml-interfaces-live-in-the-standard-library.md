+++
title = "Statistics and ML interfaces live in the standard library"
status = "accepted"
date = "2026-12-29"
tags = ["stdlib", "interface"]
docs = ["crates/typr-cli/configs/std/stats_interfaces.ty", "crates/typr-cli/configs/std/ml_interfaces.ty"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

Step 4 of `plan_interface.md` adds interfaces for statistics and machine learning. The study behind the plan recommends keeping them outside the core of the standard library, in dedicated modules. TypR has no optional standard module: every `.ty` file of the standard library is loaded in every project. No primitive satisfies these interfaces, so declaring them emits no R. The maintainer chose this placement on 2026-12-29.

## Decision

`ContinuousDistribution`, `DiscreteDistribution` and `OnlineStatistic<X, R>` are declared in `configs/std/stats_interfaces.ty`. `Predictor<X, Y>`, `Transformer<X, Y>` and `Estimator<X, Y>` are declared in `configs/std/ml_interfaces.ty`. Both files are always loaded.

## Alternatives considered

- **Examples to copy**, documented on the site. Nothing is added to the standard library, but two libraries would each declare their own `Predictor`.
- **Wait for optional modules or a separate TypR package.** Neither exists, and no design is planned.

## Consequences

These six type names are taken in every project. A user type of the same name takes precedence.

Moving them to an optional module later breaks the programs that use them. Reopen this decision when TypR has optional standard modules.

## User impact

The six interfaces can be used without any import.

## Revisions

- 2026-12-29: Status proposed -> accepted.
