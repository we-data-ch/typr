+++
title = "Default is an interface with a witness value"
status = "accepted"
date = "2026-12-29"
tags = ["type-system", "interface", "stdlib"]
docs = ["crates/typr-cli/configs/std/ord.ty", "rfcs/0000-parametrized-interfaces.md"]
proposed_by = "agent"
validated_by = "human:Fabrice"
+++

## Context

A study of the interfaces of C#, Rust and Haskell (2026-12-29) proposed `Default` for the standard library. In Rust, `default()` takes no argument and the expected type selects the implementation.

TypR cannot do that. A function is emitted as an S3 method chosen by the class of its first argument (decision 0034), and overloads are told apart by their first parameter only. `interface { default: () -> Self }` is accepted today, but no type can satisfy it.

## Decision

`Default` is an interface whose method takes a value of the type, called the witness, and ignores its content:

```typr
type Default <- interface { default_of: (Self) -> Self };

let default_of <- fn(a: Config): Config { Config:{ retries = 3 } };
let reset <- fn(a: Default@A): Default@A { a.default_of() };
```

The witness only selects the method. An implementation must not read it: `default_of(a)` returns the same value for every `a` of the type. The compiler does not check this law, so the documentation states it.

An interface method never relies on the expected return type to be selected.

## Alternatives considered

- **Selection by the return type**, as in Rust and Haskell. It needs the static type at run time, or one R function per call site. Both go against decision 0034.
- **A record of functions**, as chosen for `Monoid` (decision 0057). It works, but the caller must build and pass a record that holds a single value; passing the default value itself is then simpler.
- **A turbofish without a value**, `default<Config>()`. It reads better, but the interface could not express it. It stays possible later as sugar.
- **No `Default` at all.** Calling the constructor function of a type covers the non-generic uses.

## Consequences

A generic function can reset or pad a value it already holds. It cannot create a value from nothing: with an empty array there is no witness, and the caller must pass the default value.

The same shape applies to `Parse` and `TryFrom`, with `(Self, char) -> Option<Self>`, once case 0241 is fixed.

This was checked on compiler 0.7.1, with a record and with `int`. `Default` is not in the standard library yet. Reopen this decision if TypR gains dispatch on a type argument.

## Revisions

- 2026-12-29: Status proposed -> accepted.
