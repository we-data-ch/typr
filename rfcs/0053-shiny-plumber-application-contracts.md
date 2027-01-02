- **Status:** accepted
- **RFC PR:** n/a (validated in session)
- **Tracking issue:**
- **Implemented in:**
- **Start date:** 2027-01-02

# Typed application contracts for Shiny and Plumber

## Summary

TypR gains an application-contract layer for Shiny and Plumber projects. A project can declare `[project] kind = "shiny"` or `[project] kind = "plumber"`; `typr new --template` scaffolds the project, `typr build` emits an `app.R`, and `typr run` starts the corresponding R application with streaming output. Shiny uses existing typed functions together with opaque and external boundaries for reactive and UI values. Plumber route annotations attached to typed functions generate a checked R adapter. Existing R-package projects and raw R code retain their current behavior.

This RFC does not type the complete Shiny reactive graph, implement general HTTP coercion, or generate OpenAPI. Those are separate proposals.

## Motivation

`typr new` currently creates an R package with `TypR/main.ty`, while `typr run` sources the generated project and optionally calls `Main$main`. There is no application-specific entry point, no `shiny::runApp` or `plumber::plumb` runner, and no shared project layout for Shiny and Plumber applications.

The interop gap is visible in ordinary Shiny code. This TypR expression is rejected because `shiny` is treated as a variable rather than as an R namespace:

```typr
let page <- shiny::fluidPage("hello");
```

The current diagnostic includes `Undefined variable 'shiny'`. Raw R blocks and explicit `@extern`/`@importFrom` declarations work, but each project must rediscover the boundary pattern and there is no application contract to check.

Plumber has a related problem. A `#*` annotation is presently just a TypR comment. It can be emitted next to an S3 method rather than next to a plain function that Plumber can register, and there is no rule connecting the route, its parameters, and the typed function's result.

A stable application contract is also needed by the editor integrations: they should delegate application startup to the CLI instead of implementing separate Shiny or Plumber compilers.

## Guide-level explanation

### Application projects

Create an application with a template:

```bash
typr new members --template shiny
typr new users_api --template plumber
```

The template writes `typr.toml` with the application kind:

```toml
[project]
kind = "shiny" # or "plumber"; an absent kind means "r"
```

An application uses the existing R-project markers and a TypR application entry point:

```text
members/
├── DESCRIPTION
├── NAMESPACE
├── typr.toml
├── TypR/
│   └── app.ty
├── R/                 # generated support code
├── app.R              # generated application entry point
├── www/               # Shiny static assets; optional
└── tests/
```

`DESCRIPTION` and `NAMESPACE` remain the R dependency and project markers. `TypR/app.ty` is the entry point for an application project; `TypR/main.ty` remains the entry point for an R-package project. `typr check`, `typr build`, and `typr run` are run from the project root. `typr build` writes `app.R` and the support files without starting a server.

For an application project, `typr run` builds first and then starts the appropriate R application. `--host` and `--port` override the corresponding Shiny or Plumber defaults and are rejected for an R-package project. The CLI streams stdout and stderr and keeps the server process under the caller's control; it does not collect the output until the server exits.

Dependencies are declared explicitly in `DESCRIPTION` and managed through `uvr`. The template does not silently install packages.

### Shiny boundaries

Shiny's reactive and UI code remains the place where R's non-standard evaluation is explicit. TypR types the business logic and the values crossing a declared boundary; it does not claim to type the whole reactive graph.

```typr
@importFrom shiny fluidPage;
@fluidPage: (Any) -> Foreign<Any>;

type User <- list { id: int, name: char, active: bool };
opaque ReactiveUser <- Any;
@extern shiny::reactive: (() -> [User]) -> ReactiveUser;

let active_only <- fn(members: [User]): [User] {
  members.filter(\(u) u$active)
};

let team: ReactiveUser <- reactive(fn(): [User] { [] });
let read_team <- extern (r: ReactiveUser) -> [User] r#"r()"#;

let ui <- fn(): Foreign<Any> {
  R {
    shiny::fluidPage("Members")
  }
};
```

`ReactiveUser` is an opaque label for one concrete reactive value. `read_team` is the checked boundary for reading it. `input`, `output`, `session`, `render*`, and other NSE-heavy plumbing can remain in `R {}` blocks. Their contents are not type-checked by this RFC. Curated external definitions can provide the declarations for frequently used Shiny functions; generated `T3` definitions provide names and arity, not additional type safety.

This RFC does not introduce general `pkg::name` resolution. Existing member-access semantics stay unchanged; package calls use explicit declarations or raw R until a separate namespace RFC says otherwise.

### Plumber routes

A Plumber route is attached to a top-level typed function with the existing Plumber comment convention:

```typr
type User <- list { id: char, name: char, email: char };

#* @get /user/<id>
#* @serializer json
@pub let get_user <- fn(id: char): User {
  User:{
    id = id,
    name = "Ada",
    email = "ada@example.com"
  }
};
```

In a project whose kind is `plumber`, a contiguous `#*` block immediately before the declaration, including any visibility annotations, declares a route. In an R-package project, those comments retain their existing behavior. The initial route contract supports:

- `@get`, `@post`, `@put`, `@patch`, and `@delete` with a path;
- an optional `@serializer json` annotation;
- path placeholders whose names exactly match function parameters;
- `char` path parameters only;
- a record return type for which the compiler already emits `validate_<Type>`.

One route block declares one route for one function. Query parameters, request bodies, numeric or boolean coercion, arrays, and other return types are not part of this initial contract. They remain available through an explicit handwritten `extern` R adapter. Unsupported route annotations attached to a typed function in a Plumber project are contract errors; they are not silently ignored.

Visibility remains governed by the existing `@pub` and `@export` rules. The route adapter is hidden from the package namespace but is visible to Plumber when `app.R` is scanned.

## Reference-level explanation

### Syntax and published contracts

This phase introduces no new TypR keyword or parser lexeme. It adds the following published contracts:

- `[project] kind`: `"r"`, `"shiny"`, or `"plumber"`, defaulting to `"r"` when absent;
- `typr new --template shiny|plumber`;
- `TypR/app.ty` as the application entry point and generated `app.R` as the application source scanned or run by R;
- `typr run --host <host> --port <port>` for application projects;
- the Plumber route-contract rules above.

The route pass reads comments only after the ordinary TypR parse and type check. It does not change comment parsing, operator parsing, or the meaning of `#*` in existing R-package projects.

### Typing rules

For Shiny, the existing rules for functions, opaque aliases, `Foreign<T>`, `@extern`, and `extern` apply unchanged. No reactive inference, unification rule, or subtyping rule is added. A value inside `R {}` remains dynamically typed.

For Plumber, the function body is checked by the ordinary TypR type checker. The application pass then checks the route contract:

1. the route method and path are valid;
2. every `<name>` placeholder has exactly one same-named function parameter;
3. every function parameter needed by the route is a `char` path parameter;
4. the return type is a record with an available generated validator;
5. the function is top-level and its declaration is unambiguous.

A violation is reported at the route declaration. It is not deferred to R runtime. These checks do not alter ordinary function calls or the existing treatment of unannotated code.

External definitions retain the accepted trust and degradation model. A missing or untrusted definition never becomes a new build failure merely because an application uses Shiny or Plumber. An explicitly invalid route declaration is different: it is an error in the project's own contract.

### Emitted R

The output remains readable R and uses the existing generated support functions; no TypR runtime or companion package is required.

For the Shiny `ui` example, the generated application source contains the equivalent of:

```r
ui <- function() {
  shiny::fluidPage("Members")
}
```

Reactive reads use the existing `extern` boundary assertions. The RFC adds no reactive runtime.

For the Plumber example, the generated `app.R` contains the route annotations and a plain adapter, rather than relying on an S3 method as the route target. The adapter has the following required shape; support-function names may be normalized by the existing transpiler:

```r
#* @get /user/<id>
#* @serializer json
.typr_route_get_user <- function(id) {
  value <- get_user(id |> typr_as_Character())
  validate_User(value)
}
```

The adapter uses the existing TypR value constructor and validator. It does not call the typed function with an unchecked raw R value. The generated support preamble remains in `app.R` or the existing `R/` support files.

The CLI invokes the standard R entry points from the project root:

```r
# Shiny
shiny::runApp(".", host = host, port = port)

# Plumber
plumber::plumb("app.R")$run(host = host, port = port)
```

For a project without an application kind, generated R and `typr run` are unchanged.

### Error messages

A path parameter mismatch produces:

```text
Route contract error in 'get_user': path parameter '<id>' does not match a function parameter.
  help: rename the parameter to 'id' or change the route path.
```

An unsupported path type produces:

```text
Route contract error in 'get_user': parameter 'id' has type int; only char path parameters are supported by this RFC.
  help: use a handwritten `extern` R adapter or wait for the HTTP coercion RFC.
```

A return type without the required validator produces:

```text
Route contract error in 'get_user': return type User has no generated validator.
  help: use a record with a generated validator or a handwritten `extern` R adapter.
```

## Verdict changes

No existing witness changes verdict. The following witnesses are added for a Plumber application fixture; the fixture supplies `[project] kind = "plumber"`:

```typr
#@witness RFC-0053
#@expect compiles
#@pending RFC-0053
type User <- list { id: char, name: char };
#* @get /user/<id>
let get_user <- fn(id: char): User {
  User:{ id = id, name = "Ada" }
};
```

```typr
#@witness RFC-0053
#@expect rejects
#@pending RFC-0053
#* @get /user/<id>
let get_user <- fn(other: char): char { other };
```

## Gradual typing

A project without `[project] kind` behaves exactly as before. Raw R and unannotated TypR remain valid. Application contracts are opt-in through the project kind and, for Plumber, through route comments. Shiny projects can type only their business logic and boundaries while leaving reactive plumbing in raw R. Generated `T3` package definitions do not silently turn dynamic R calls into checked ones.

## Drawbacks

- One RFC covers two ecosystems and therefore has a larger implementation surface than a single-language feature.
- Plumber's `#*` comments couple the contract to Plumber's annotation format. The route pass must remain conservative so existing comments are not reinterpreted outside Plumber projects.
- The initial `char`-only route contract is intentionally limited; numeric and structured HTTP inputs require a later coercion design.
- Shiny's raw R boundaries remain unchecked. A typed business function does not make the whole reactive application type-safe.
- Generated adapters and a new application layout add files and concepts that must be documented and tested.

## Rationale and alternatives

The design favors checked boundaries over an attempted model of Shiny's complete reactive graph. Modeling `input`, `output`, `session`, `reactive`, and `render*` as ordinary TypR values would require new semantics for NSE and dynamic R and could produce unsound guarantees.

The design also avoids changing `pkg::name` resolution in this RFC. That would alter existing member-access behavior and is a separate language decision. Explicit declarations and raw R are the smaller, safer step.

Automatic HTTP coercion and OpenAPI generation are deferred because they depend on validation and coercion contracts that are not settled by this RFC. The initial Plumber adapter supports only inputs and outputs for which the compiler can already provide a checked boundary.

Combining Shiny and Plumber in one RFC is justified by their shared project kind, entry point, generated `app.R`, and CLI runner contract. Their language rules remain separate and can be implemented independently.

Doing nothing leaves applications dependent on per-project raw R glue and editor-specific startup commands, without a shared contract or reproducible generated entry point.

## Prior art

- Shiny's `reactive`, `moduleServer`, `input`/`output`/`session`, and NSE-heavy UI functions are the primary application model.
- Plumber's `#*` annotations and `plumber::plumb()` are the route and runner model.
- R's dynamic evaluation is the reason for opaque boundaries rather than a claim of whole-application static checking.
- RFC 0031's external type definitions provide the package-signature mechanism; RFC 0039's draft validation and coercion proposals are not prerequisites for this RFC.
- DefinitelyTyped and OpenAPI are useful prior art for package signatures and future HTTP documentation, respectively.

## Unresolved questions

- Should a future version allow several route blocks on one function, or require separate adapter functions as at present?
- Should application projects eventually use a separate workspace layout instead of reusing the R-package markers? The proposal uses the existing markers to avoid a second project-detection mechanism.
- The discrepancy between the documentation of whole-definition degradation and accepted decision 0017 must be resolved separately before implementation relies on that behavior.
- LSP project-context loading and editor-specific runners are tooling work governed by the decision log; this RFC defines the CLI and generated-R contracts they should consume.

## Future possibilities

- Numeric, boolean, query, and request-body coercion with explicit lossless rules.
- OpenAPI generation from route and record contracts.
- General R namespace resolution for `pkg::name` calls.
- A type-checked Shiny reactive graph and `testServer` integration.
- Hot reload, debugger integration, and native RStudio/Positron/Vim application runners.

## Implementation checklist

- [ ] Add Shiny and Plumber cases for valid and invalid application contracts, including golden R output.
- [ ] Add CLI tests for templates, project kinds, route diagnostics, and runner argument handling without leaving server processes running.
- [ ] Add curated Shiny, bslib, and Plumber definitions through the existing registry process.
- [ ] Share the project-context loader between CLI and LSP without changing the accepted trust model.
- [ ] Add editor smoke tests and document the application commands in `typr.github.io` in the same release.
- [ ] Run `typr syntax --write` only if the implementation changes the syntax manifest; this proposal does not require a new lexeme.
- [ ] Update `syntaxe.md` in both repositories if syntax changes.
- [ ] Fill in `Tracking issue:` and `Implemented in:` as the work lands.
