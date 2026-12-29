# --- Utilitaires de Typage ---

#' @title Ajout d'une structure de classe
struct <- function(x, new_class, typed_dim = NULL) {
  if (is.null(x)) return(NULL)
  
  # Fusion propre des classes sans doublons
  class(x) <- unique(c(class(x), new_class))
  
  if (!is.null(typed_dim)) {
    attr(x, "typed_dim") <- typed_dim
  }
  
  x
}

#' @title Changement forcé de type
let_type <- function(x, new_class) {
  # On retire les classes actuelles puis on applique le nouveau constructeur
  unclass(x) |> new_class()
}

#' @title Fusion shallow pour le spread operator (`{ ...x, a = 1 }`)
spread <- function(base, override) {
  out <- base
  for (nm in names(override)) {
    out[[nm]] <- override[[nm]]
  }
  out
}

#' @title Fusion explicite/spread pour les constructeurs record (`TypeName:{ ...x }`)
typr_spread_record <- function(explicit, spread) {
  if (is.null(spread)) {
    return(explicit)
  }
  if (!is.list(spread)) {
    stop("`.spread` must be a list (record) in TypR constructors.")
  }
  merged <- spread
  merged[names(explicit)] <- explicit
  merged
}

#' @title Contrat de type runtime pour le mode `typr build --checked`
#'
#' @description
#' (soundness_transpilation.md Phase A). Jamais un mode de production : un
#' oracle sémantique pour lab/ et cases/. `expected` est soit une chaîne
#' `typeof` simple ("integer"/"double"/"character"/"logical"/"list"), soit
#' un vecteur de classes nommées (tête = classe canonique, reste = les
#' variantes acceptées pour un type union).
typr_assert_type <- function(x, expected, loc, what, by = "typr --checked") {
  ok <- if (is.character(expected) && length(expected) > 1L) {
    any(vapply(expected, function(cls) inherits(x, cls), logical(1)))
  } else {
    switch(expected,
      integer   = is.integer(x) || (is.numeric(x) && all(x == trunc(x))),
      double    = is.double(x),
      character = is.character(x),
      logical   = is.logical(x),
      list      = is.list(x),
      inherits(x, expected))
  }
  if (!isTRUE(ok)) {
    stop(sprintf(
      "[%s] %s at %s: expected %s, got class <%s> (typeof %s)",
      by, what, loc, paste(expected, collapse = "/"), paste(class(x), collapse = ","),
      typeof(x)), call. = FALSE)
  }
  x
}

#' @title Vérifications des types raffinés (`[int] & length(3)`, `int & (> 0)`)
#'
#' @description
#' Émises par le compilateur seulement là où il n'a pas pu prouver le
#' raffinement. Elles renvoient `x` pour s'insérer dans n'importe quelle
#' expression ; `all()`/`isTRUE()` les rendent sûres face aux vecteurs et aux NA.
# The "length" of a refined value: the row count of a data frame (its
# `length()` is the number of columns), `length()` for anything else.
typr_refine_size <- function(x) if (is.data.frame(x)) nrow(x) else length(x)

typr_refine_length <- function(x, n, loc) {
  len <- typr_refine_size(x)
  if (!isTRUE(len == n)) {
    stop(sprintf("Type refinement violation at %s: expected length %d, got %d",
                 loc, n, len), call. = FALSE)
  }
  x
}

typr_refine_length_range <- function(x, lo, lo_open, hi, hi_open, loc) {
  n <- typr_refine_size(x)
  ok <- (if (lo_open) n > lo else n >= lo) && (if (hi_open) n < hi else n <= hi)
  if (!isTRUE(ok)) {
    stop(sprintf("Type refinement violation at %s: length %d is out of bounds %s%s, %s%s",
                 loc, n, if (lo_open || is.infinite(lo)) "(" else "[", format(lo), format(hi),
                 if (hi_open || is.infinite(hi)) ")" else "]"), call. = FALSE)
  }
  x
}

typr_refine_value <- function(x, lo, lo_open, hi, hi_open, loc) {
  above <- if (lo_open) x > lo else x >= lo
  below <- if (hi_open) x < hi else x <= hi
  if (!isTRUE(all(above & below))) {
    bad <- x[!(above & below)][1L]
    stop(sprintf("Type refinement violation at %s: value %s is out of bounds %s%s, %s%s",
                 loc, format(bad), if (lo_open || is.infinite(lo)) "(" else "[", format(lo), format(hi),
                 if (hi_open || is.infinite(hi)) ")" else "]"), call. = FALSE)
  }
  x
}

# --- Validateurs générés (validate_<Type>) ---

# Validation and coercion failures use structured R conditions. The message
# stays byte-for-byte compatible with the existing generated validators.
typr_fail <- function(type, path, kind, expected, actual, message) {
  stop(structure(
    class = c(paste0("typr_", kind, "_error"), "typr_validation_error", "error", "condition"),
    list(message = message, call = NULL,
         type = type, path = path, kind = kind,
         expected = expected, actual = actual)
  ))
}

typr_coercion_fail <- function(type, path, expected, actual, message) {
  stop(structure(
    class = c("typr_cannot_convert_error", "typr_coercion_error", "error", "condition"),
    list(message = message, call = NULL,
         type = type, path = path, kind = "cannot_convert",
         expected = expected, actual = actual)
  ))
}

typr_coerce_int <- function(x, type = "", path = "") {
  if (length(x) == 1L && is.na(x)) return(NA_integer_)
  if (is.integer(x)) return(x)
  if (is.numeric(x) && length(x) == 1L && is.finite(x) && x == trunc(x) &&
      x >= -.Machine$integer.max && x <= .Machine$integer.max) return(as.integer(x))
  if (is.character(x) && length(x) == 1L && grepl("^[+-]?[0-9]+$", x)) {
    y <- suppressWarnings(as.numeric(x))
    if (!is.na(y) && is.finite(y) && y == trunc(y) &&
        y >= -.Machine$integer.max && y <= .Machine$integer.max) return(as.integer(y))
  }
  typr_coercion_fail(type, path, "integer", format(x),
                     sprintf("Coercion failed for type %s: field '%s': cannot convert %s to integer",
                             type, path, format(x)))
}

typr_coerce_num <- function(x, type = "", path = "") {
  if (length(x) == 1L && is.na(x)) return(NA_real_)
  if (is.numeric(x)) return(as.numeric(x))
  if (is.character(x) && length(x) == 1L) {
    y <- suppressWarnings(as.numeric(x))
    if (!is.na(y) && !is.nan(y)) return(y)
  }
  typr_coercion_fail(type, path, "numeric", format(x),
                     sprintf("Coercion failed for type %s: field '%s': cannot convert %s to numeric",
                             type, path, format(x)))
}

typr_coerce_bool <- function(x, type = "", path = "") {
  if (length(x) == 1L && is.na(x)) return(NA)
  if (is.logical(x)) return(x)
  if (is.character(x) && length(x) == 1L && x %in% c("TRUE", "FALSE")) {
    return(as.logical(x))
  }
  typr_coercion_fail(type, path, "logical", format(x),
                     sprintf("Coercion failed for type %s: field '%s': cannot convert %s to logical",
                             type, path, format(x)))
}

typr_coerce_each <- function(x, helper, type = "", path = "") {
  if (is.null(x) || identical(x, NA)) return(x)
  if (is.data.frame(x)) return(x)
  elements <- as.list(typr_elements(x))
  for (i in seq_along(elements)) {
    element_path <- sprintf("%s[%d]", path, i)
    elements[[i]] <- helper(elements[[i]], type, element_path)
  }
  if (length(elements) == 0L) return(x)
  out <- unlist(elements, use.names = FALSE)
  if (!is.null(names(x))) names(out) <- names(x)
  out
}

# Préfixe l'échec d'un raffinement par le type et le champ concernés.
typr_check_refinement <- function(type, path, expected, what, check, actual = NULL) {
  tryCatch(check, error = function(e) {
    if (is.null(actual)) actual <- ""
    if (nzchar(path)) {
      message <- paste0(what, ": ", conditionMessage(e))
    } else {
      detail <- sub("^.*: (value|length) ", "\\1 ", conditionMessage(e))
      message <- sprintf("Validation failed for type %s: %s", type, detail)
    }
    typr_fail(type, path, "refinement", expected, format(actual), message)
  })
}

typr_check_enum <- function(type, path, x, allowed, what) {
  bad <- x[!is.na(x) & !(x %in% allowed)]
  if (length(bad) > 0L) {
    show <- function(v) if (is.character(v)) paste0("\"", v, "\"") else as.character(v)
    message <- sprintf("%s must be one of %s, got %s",
                       what, paste(show(allowed), collapse = ", "), show(bad[1L]))
    typr_fail(type, path, "not_in_set",
              paste("one of", paste(show(allowed), collapse = ", ")),
              show(bad[1L]), message)
  }
}

typr_check_fields <- function(x, fields, what) {
  missing_fields <- setdiff(fields, names(x))
  if (length(missing_fields) > 0L) {
    stop(sprintf("%s is missing fields: %s",
                 what, paste(missing_fields, collapse = ", ")), call. = FALSE)
  }
}

# Les valeurs non `NA` d'un champ `T | na`, ou NULL s'il n'y en a aucune.
typr_present <- function(x) {
  if (!is.atomic(x)) return(x)
  x <- x[!is.na(x)]
  if (length(x) == 0L) NULL else x
}

typr_unwrap <- function(x) if (inherits(x, "typed_vec")) x$data else x

# Un tableau d'atomiques sous forme de vecteur (`typed_vec` ou liste venue de JSON).
typr_atomic <- function(x) {
  x <- typr_unwrap(x)
  if (is.list(x) && all(vapply(x, function(e) is.atomic(e) && length(e) == 1L, logical(1)))) {
    unlist(x)
  } else {
    x
  }
}

# Les enregistrements d'un tableau. Un data frame se contrôle d'un bloc.
typr_elements <- function(x) {
  x <- typr_unwrap(x)
  if (is.data.frame(x)) list(x) else x
}

# --- Génériques S3 ---

get <- function(a, ...) UseMethod("get")
apply <- function(X, ...) UseMethod("apply")
reduce <- function(vec, ...) UseMethod("reduce")
fold <- function(vec, ...) UseMethod("fold")
as_vec <- function(x, ...) UseMethod("as_vec")
max <- function(a, ...) UseMethod("max")
min <- function(a, ...) UseMethod("min")
replace <- function(a, ...) UseMethod("replace")
append <- function(a, ...) UseMethod("append")
plot <- function(a, ...) UseMethod("plot")
expect_equal <- function(a, ...) UseMethod("expect_equal")
set <- function(a, ...) UseMethod("set")
update <- function(a, ...) UseMethod("update")
state <- function(a, ...) UseMethod("state")
map <- function(a, ...) UseMethod("map")
derive <- function(a, ...) UseMethod("derive")
unwrap <- function(a, ...) UseMethod("unwrap")
unwrap_or <- function(a, ...) UseMethod("unwrap_or")
expect <- function(a, ...) UseMethod("expect")
is_some <- function(a, ...) UseMethod("is_some")
is_none <- function(a, ...) UseMethod("is_none")
factor <- function(a, ...) UseMethod("factor")
annotate_factor <- function(a, ...) UseMethod("annotate_factor")
nlevels <- function(a, ...) UseMethod("nlevels")

# User validator hook for record types: `as.T` calls typr_validate() after the
# internal validate_T. Default is identity; users extend it with typr_validate.T.
# Not called `validate`: that name belongs to user code (and to packages such as
# typrtools that export a `validate()` of their own).
typr_validate <- function(x, ...) UseMethod("typr_validate")
typr_validate.default <- function(x, ...) x

# --- Méthodes par défaut et types de base ---

max.default <- function(a, ...) base::max(a, ...)
min.default <- function(a, ...) base::min(a, ...)
replace.default <- function(a, ...) base::replace(a, ...)
append.default <- function(a, ...) base::append(a, ...)
plot.default <- function(a, ...) base::plot(a, ...)
# RFC-0033 rule 4: forwarders that look at the representation erase TypR's tags first.
expect_equal.default <- function(a, b, ...) testthat::expect_equal(erase(a), erase(b), ...)
# `cat` is a plain (non-S3-generic) base-R function; the `.default` is both the
# UseMethod fallback and where TypR's own boxing is peeled off each argument so
# `cat("x:", x)` prints bare values, not `attr(,"class")` noise.
cat.default <- function(...) {
  args <- lapply(list(...), to_native)
  do.call(base::cat, args)
  invisible(NULL)
}

# The string/file/system helpers below (default.ty, file.ty, system.ty) are
# plain, non-S3-generic base-R functions (see r_name_lint's Phase C database,
# soundness_transpilation.md). Without a `.default` fallback, the UseMethod
# stub generic_functions.R emits for each of them clobbers the base function
# with zero method to dispatch to — the exact `nlevels` bug shape, caught for
# all of these at once when the Phase C lint was first run against a fresh
# project. Argument order below mirrors each `.ty` signature (see
# configs/std/default.ty / file.ty / system.ty), which already matches base
# R's own argument order in every case.
nchar.default      <- function(a, ...) base::nchar(a, ...)
sd.default         <- function(a, ...) base::sd(a, ...)
substr.default     <- function(a, b, e, ...) base::substr(a, b, e)
sub.default        <- function(a, b, c, ...) base::sub(a, b, c, ...)
gsub.default       <- function(a, b, c, ...) base::gsub(a, b, c, ...)
strsplit.default   <- function(s, d, ...) base::strsplit(s, d, ...)[[1]]
tolower.default    <- function(a, ...) base::tolower(a)
toupper.default    <- function(a, ...) base::toupper(a)
startsWith.default <- function(a, b, ...) base::startsWith(a, b)
endsWith.default   <- function(a, b, ...) base::endsWith(a, b)
join.default       <- function(a, s, ...) base::paste(a, collapse = s)
contains.default   <- function(a, b, ...) base::grepl(a, b, fixed = TRUE)
grepl.default      <- function(a, b, ...) base::grepl(a, b, ...)
setwd.default      <- function(a, ...) base::setwd(a)
unlink.default     <- function(a, ...) base::unlink(a, ...) == 0L
system2.default <- function(command, args = character(), stdout = "", stderr = "", stdin = "", ...) {
  base::system2(command, args = args, stdout = stdout, stderr = stderr, stdin = stdin, ...)
}

# `version` is only ever meaningfully defined for `State<T>` (see
# `version.State` below) — there is no sensible base-R fallback, so the
# `.default` gives a clear, localized error instead of the generic "no
# applicable method" UseMethod message.
version.default <- function(x, ...) {
  stop(sprintf(
    "version() is only defined for State<T> values, got class <%s>",
    paste(class(x), collapse = ",")), call. = FALSE)
}

apply.default <- function(X, ...) {
  # Si MARGIN est présent, c'est probablement un appel à base::apply
  args <- list(...)
  if (is.numeric(X) || is.array(X) || is.matrix(X)) {
    return(do.call(base::apply, c(list(X), args)))
  }
  base::apply(X, ...)
}

get.default <- function(a, name, ...) {
  if (is.list(a)) a[[name]] else base::get(name, pos = a, ...)
}

# Arrays (and atomic vectors) are already iterable: `as_vec` is the identity,
# R iterates them natively in `for (x in ...)`.
as_vec.default <- function(x, ...) x

# `replace` would grow the vector past its end and pad it with `NA`, which an `int` must never
# hold: an index out of range is an error, as for `v[i]`.
set_at.default <- function(a, i, val) {
  if (i < 1 || i > length(a)) stop("subscript out of bounds")
  replace(a, i, val)
}

get.data <- function(a, name) {
  a$data[[1]]
}

get.list <- function(a, name) {
  a$data[[1]][[name]]
}

get.any <- function(a, name) {
  a[[name]]
}

Integer <- function(x) {
  dim <- attr(x, "typed_dim") %||% length(x)
  struct(x, c("Integer", "integer", "Any", "Generic"), typed_dim = dim)
}

Number <- function(x) {
  dim <- attr(x, "typed_dim") %||% length(x)
  struct(x, c("Number", "numeric", "Any", "Generic"), typed_dim = dim)
}

Character <- function(x) {
  dim <- attr(x, "typed_dim") %||% length(x)
  struct(x, c("Character", "character", "Any", "Generic"), typed_dim = dim)
}

Boolean <- function(x) {
  dim <- attr(x, "typed_dim") %||% length(x)
  struct(x, c("Boolean", "logical", "Any", "Generic"), typed_dim = dim)
}

as.Generic <- function(x) x |> struct(c('Generic', 'Any'))

# Opérateur de coalescence nulle utilitaire
`%||%` <- function(a, b) if (!is.null(a)) a else b

# --- Affichage des types de base ---

print.Integer   <- function(x, ...) { cat(unclass(x), fill = TRUE); invisible(x) }
print.Character <- function(x, ...) { cat(unclass(x), fill = TRUE); invisible(x) }
print.Boolean   <- function(x, ...) { cat(unclass(x), fill = TRUE); invisible(x) }
print.Number    <- function(x, ...) { cat(unclass(x), fill = TRUE); invisible(x) }

# --- Opérateurs ---

# Integer overflow is a runtime error, not an `NA`: an `int` never holds `NA`
# (rfcs/0032-compilation-targets.md, §2). R's own `+`/`-`/`*` turn an overflow
# into `NA` with a warning, which would break that invariant, so the arithmetic
# of `Integer` is checked here. An `NA` in the result that was in neither operand
# can only come from an overflow. Other warnings (recycling...) are re-signalled.
Ops.Integer <- function(e1, e2) {
  if (!(.Generic %in% c("+", "-", "*"))) return(NextMethod())
  warns <- list()
  r <- withCallingHandlers(
    NextMethod(),
    warning = function(w) {
      warns[[length(warns) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  if (is.integer(r) && anyNA(r) && !anyNA(e1) && !anyNA(e2)) stop("integer overflow", call. = FALSE)
  for (w in warns) warning(w)
  r
}

# An overloaded operator is resolved on its first operand, but R looks for a
# method on both. When it finds two different ones, such as `*.Money` and
# `Ops.Integer` for `Money * int`, it asks `chooseOpsMethod` (R >= 4.3), whose
# base default picks neither. Here the first operand decides. An `Integer` on the
# left keeps R's own rule: no operator can be overloaded on it (T077).
chooseOpsMethod.default <- function(x, y, mx, my, cl, reverse) {
  !reverse && !inherits(x, "Integer")
}

`%==%.default` <- function(x, y) {
  unclass(x) == unclass(y)
}

# --- Classe typed_vec ---

# TRUE when the `typed_vec`s in `x` are the rows of a nested array, which must be
# kept. A `typed_vec` of length 1 may also be a wrapped value (`reduce`): it is
# a row only when `dim` has several dimensions.
typr_holds_rows <- function(x, dim) {
  length(dim) > 1 ||
    (dim[1] == length(x) && any(vapply(x, function(el) length(el$data), integer(1)) != 1L))
}

# The innermost elements of a nested array, row by row.
typr_cells <- function(x) {
  cells <- x$data
  for (d in attr(x, "typed_dim")[-1]) {
    cells <- unlist(lapply(cells, function(el) {
      if (inherits(el, "typed_vec")) el$data
      else if (is.atomic(el)) as.list(unclass(el))
      else list(el)
    }), recursive = FALSE)
  }
  as.list(cells)
}

typed_vec <- function(..., dim = 0) {
  x <- list(...)

  if (length(x) == 0) {
    return(structure(
      list(data = list()),
      class = "typed_vec",
      typed_dim = dim
    ))
  }

  # Vérification si tous les éléments sont déjà des typed_vec
  all_typed <- vapply(x, inherits, logical(1), what = "typed_vec")

  if (all(all_typed) && !typr_holds_rows(x, dim)) {
    combined_data <- unlist(lapply(x, `[[`, "data"), recursive = FALSE)
    return(structure(
      list(data = combined_data),
      class = "typed_vec",
      typed_dim = dim
    ))
  }

  structure(
    list(data = x),
    class = "typed_vec",
    typed_dim = dim
  )
}

length.typed_vec <- function(x) {
  length(x$data)
}

# No length.default: `length` is one of R's internal S3-primitive generics
# (.S3PrimitiveGenerics), not a plain closure-based generic like nchar/sd.
# `length` is also blacklisted from the typed UseMethod-stub codegen
# (BLACKLIST in standard_library.rs), so bare `length()` still resolves to
# the real base primitive, which already falls through to its internal C
# implementation for any class with no matching method — no `.default`
# needed. Adding one that forwards via `base::length(x)` would NOT bypass
# dispatch (internal-generic re-dispatch fires again on the still-classed
# `x` regardless of namespace-qualification) and recurses infinitely for
# every classed value, confirmed with a minimal `length.default <-
# function(x, ...) base::length(x); length(structure(1:3, class="foo"))`.

`[[.typed_vec` <- function(x, i) {
  if (is.character(i)) {
    lapply(x$data, `[[`, i)
  } else {
    x$data[[i]]
  }
}

get.typed_vec <- function(a, name) {
  a$data[[1]][[name]]
}

apply.typed_vec <- function(X, FUN, ...) {
  # Appliquer la fonction à chaque élément de data et ré-emballer
  typed_vec(lapply(X$data, FUN, ...))
}

vec_apply <- function(f, ...) {
  # `f` is called from the caller's environment: S3 dispatch looks for the
  # methods there, and std.R does not see the project's.
  caller <- parent.frame()
  args <- list(...)
  
  # Normalisation en typed_vec
  args <- lapply(args, function(x) {
    if (!inherits(x, "typed_vec")) typed_vec(x) else x
  })

  # not `vapply(args, length, ...)`: called from base, it would miss
  # `length.typed_vec` and always answer 1
  lengths <- vapply(args, function(x) length(x$data), integer(1))
  n <- max(lengths)

  if (any(lengths == 0)) {
    return(typed_vec(dim = 0))
  }

  if (any(n %% lengths != 0)) {
    stop("Incompatible vector lengths for recycling")
  }

  # Recyclage des données
  recycled <- lapply(args, function(x) {
    if (length(x) == n) x$data else rep(x$data, length.out = n)
  })

  results <- vector("list", n)
  for (i in seq_len(n)) {
    elements <- lapply(recycled, `[[`, i)
    results[[i]] <- do.call(f, elements, envir = caller)
  }

  # Si tous les résultats sont des typed_vec, on les combine
  all_typed <- vapply(results, inherits, logical(1), what = "typed_vec")
  
  if (all(all_typed) && length(results) > 0 && !typr_holds_rows(results, n)) {
    combined_data <- unlist(lapply(results, `[[`, "data"), recursive = FALSE)
    return(structure(
      list(data = combined_data),
      class = "typed_vec",
      typed_dim = n
    ))
  }

  structure(
    list(data = results),
    class = "typed_vec",
    typed_dim = n
  )
}

vec_apply_fun <- function(fun_vec, ...) {
  caller <- parent.frame()
  if (!inherits(fun_vec, "typed_vec")) fun_vec <- typed_vec(fun_vec)
  
  args <- lapply(list(...), function(x) {
    if (!inherits(x, "typed_vec")) typed_vec(x) else x
  })

  lengths <- c(length(fun_vec), vapply(args, function(x) length(x$data), integer(1)))
  n <- max(lengths)

  if (any(lengths == 0)) return(typed_vec(dim = 0))
  if (any(n %% lengths != 0)) stop("Incompatible vector lengths")

  funs <- if (length(fun_vec) == n) fun_vec$data else rep(fun_vec$data, length.out = n)
  recycled_args <- lapply(args, function(x) {
    if (length(x) == n) x$data else rep(x$data, length.out = n)
  })

  results <- vector("list", n)
  for (i in seq_len(n)) {
    f <- funs[[i]]
    params <- lapply(recycled_args, `[[`, i)
    results[[i]] <- do.call(f, params, envir = caller)
  }

  all_typed <- vapply(results, inherits, logical(1), what = "typed_vec")
  
  if (all(all_typed) && length(results) > 0 && !typr_holds_rows(results, n)) {
    combined_data <- unlist(lapply(results, `[[`, "data"), recursive = FALSE)
    return(structure(
      list(data = combined_data),
      class = "typed_vec",
      typed_dim = n
    ))
  }

  structure(
    list(data = results),
    class = "typed_vec",
    typed_dim = n
  )
}

reduce.typed_vec <- function(vec, f, init = NULL) {
  if (!inherits(vec, "typed_vec")) vec <- typed_vec(vec)
  
  n <- length(vec)
  if (n == 0) {
    if (is.null(init)) stop("Cannot reduce empty vector without initial value")
    return(init)
  }
  
  # Utilisation de la fonction Reduce de base pour plus de robustesse
  res <- if (is.null(init)) {
    Reduce(f, vec$data)
  } else {
    Reduce(f, vec$data, init = init)
  }
  
  # Si le résultat est un typed_vec, on extrait la donnée (comportement original)
  if (inherits(res, "typed_vec")) res <- res$data[[1]]
  
  structure(
    list(data = list(res)),
    class = "typed_vec",
    typed_dim = 1
  )
}

sum.default <- function(x, ...) base::sum(x, ...)

# Étape ③ : reduce sur un vecteur atomique nu — résultat scalaire, conforme à
# la signature `@reduce: ([#N, T], (T, T) -> T) -> T` (contrairement au quirk
# préexistant de reduce.typed_vec qui ré-emballe dans un typed_vec).
reduce.default <- function(vec, f, init = NULL) {
  vals <- as.list(unclass(vec))
  if (length(vals) == 0) {
    if (is.null(init)) stop("Cannot reduce empty vector without initial value")
    return(init)
  }
  if (is.null(init)) {
    Reduce(function(a, b) f(a, b), vals)
  } else {
    Reduce(function(a, b) f(a, b), vals, init = init)
  }
}

sum.typed_vec <- function(x, ...) {
  if (length(attr(x, "typed_dim")) > 1) x <- do.call(typed_vec, typr_cells(x))
  reduce(x, `+`)
}

vec_reduce <- function(vec, f, init = NULL) reduce(vec, f, init)

fold.typed_vec <- function(vec, init, f, ...) {
  Reduce(function(acc, x) f(acc, x), vec$data, init)
}

# Étape ③ : version atomique directe (un scalaire isolé se comporte comme un
# vecteur de longueur 1, comme avant via le wrap typed_vec).
fold.default <- function(vec, init, f, ...) {
  Reduce(function(acc, el) f(acc, el), as.list(unclass(vec)), init)
}

extend <- function(vec, ...) UseMethod("extend")

extend.typed_vec <- function(vec, x) {
  structure(
    list(data = c(vec$data, list(x))),
    class = "typed_vec",
    typed_dim = c(length(vec) + 1L, attr(vec, "typed_dim")[-1])
  )
}

# Étape ③ : extension d'un vecteur atomique nu — c() strip le boxing de
# l'élément ajouté, TypR ré-annote depuis le type statique si nécessaire.
extend.default <- function(vec, x) {
  c(vec, x)
}

vec_extend <- function(vec, x) extend(vec, x)

print.typed_vec <- function(x, ...) {
  dims <- attr(x, "typed_dim")
  data <- x$data
  n <- length(data)

  if (n == 0) {
    cat("typed_vec(0)\n")
    return(invisible(x))
  }

  # Si pas de dimensions ou 1D, affichage linéaire amélioré
  if (is.null(dims) || length(dims) <= 1 || (length(dims) == 1 && dims == 0)) {
    cat("typed_vec [", n, "]\n", sep = "")
    for (i in seq_len(n)) {
      cat("[", i, "] ", sep = "")
      el <- data[[i]]
      if (is.function(el)) cat("<function>\n") else print(el)
    }
    return(invisible(x))
  }

  # --- Affichage Multidimensionnel ---
  data <- typr_cells(x)
  n <- length(data)
  if (n == 0) {
    cat("typed_vec(0)\n")
    return(invisible(x))
  }
  if (n != prod(dims)) {
    attr(x, "typed_dim") <- length(x)
    return(print.typed_vec(x, ...))
  }
  
  # Helper pour formater un élément individuel
  format_el <- function(el) {
    if (is.function(el)) return("<fun>")
    if (inherits(el, "typed_vec")) return(paste0("<vec:", length(el), ">"))
    s <- format(el)
    if (length(s) > 1) paste0(s[1], "..") else s
  }

  # Helper pour afficher une tranche 2D (Matrice)
  print_slice2d <- function(slice_data, nr, nc, header = "") {
    if (nchar(header) > 0) cat(header, "\n")
    
    # Pré-formatage pour l'alignement
    formatted <- vapply(slice_data, format_el, character(1))
    
    # Remplissage par ligne (row first)
    mat_form <- matrix(formatted, nrow = nr, ncol = nc, byrow = TRUE)
    
    # On utilise explicitement base::apply pour éviter le conflit S3
    col_widths <- base::apply(mat_form, 2, function(col) max(nchar(col), 4))
    
    # En-tête des colonnes
    cat("     ")
    for (j in 1:nc) {
      cat(sprintf("[%*s,%d]", col_widths[j] - 2, "", j), " ")
    }
    cat("\n")
    
    # Lignes
    for (i in 1:nr) {
      cat(sprintf("[%d,] ", i))
      for (j in 1:nc) {
        cat(sprintf("%*s", col_widths[j], mat_form[i, j]), " ")
      }
      cat("\n")
    }
  }

  if (length(dims) == 2) {
    print_slice2d(data, dims[1], dims[2])
  } else {
    # Pour 3D et plus : on itère sur les dimensions supérieures
    slice_size <- dims[1] * dims[2]
    num_slices <- n / slice_size
    
    high_dims <- dims[3:length(dims)]
    
    for (s in 1:num_slices) {
      # Calcul des indices pour les dimensions > 2 (basé sur le stockage column-major de R)
      # On utilise arrayInd pour retrouver les coordonnées multi-D à partir de l'index linéaire
      coords <- arrayInd(s, high_dims)
      header <- paste0(", , ", paste(coords, collapse = ", "))
      
      start_idx <- (s - 1) * slice_size + 1
      end_idx <- s * slice_size
      
      print_slice2d(data[start_idx:end_idx], dims[1], dims[2], header = header)
      if (s < num_slices) cat("\n")
    }
  }

  invisible(x)
}

# --- Option ---
# .Some(v)/.None transpile to structure(list('Some', value = v), class =
# c('Some', 'Option', 'Tag', 'list')) / structure(list('None'), class =
# c('None', 'Option', 'Tag', 'list')) — see the union variant constructor
# pipeline. Both variants share the 'Option' class, so a single method
# dispatching on it (rather than separate .Some/.None methods) covers both.

# `x as! Option<T>`: the tag is checked, and `.Some` must carry a value. `T`
# has no run-time shape here, as for any generic field.
validate_Option <- function(x) {
  if (!is.list(x) || length(x) == 0 || !isTRUE(x[[1]] %in% c('None', 'Some'))) {
    typr_fail("Option", "", "wrong_class", "one of .None, .Some", class(x)[1],
              "Validation failed for type Option: expected one of .None, .Some")
  }
  if (x[[1]] == 'Some' && is.null(x[["value"]])) {
    stop("Validation failed for type Some: missing 'value' field")
  }
  x
}

# --- Monoid (interfaces.ty) ---
# A `Monoid<T>` annotation on a record ends in `as.Monoid()`. As for `Option`,
# the alias is declared by the std, so no constructor is emitted in the project.
as.Monoid <- function(x) {
  missing_fields <- setdiff(c("combine", "empty"), names(x))
  if (length(missing_fields) > 0) {
    typr_fail("Monoid", missing_fields[[1]], "missing_field", missing_fields[[1]], "missing",
              paste0("Validation failed for type Monoid: missing fields: ",
                     paste(missing_fields, collapse = ", ")))
  }
  if (!inherits(x, "Monoid")) {
    class(x) <- c("Monoid", "list")
  }
  x
}

unwrap.Option <- function(value, ...) {
  if (inherits(value, "Some")) value$value else stop("The value is not unwrappable.")
}

expect.Option <- function(value, msg, ...) {
  if (inherits(value, "Some")) value$value else stop(msg)
}

unwrap_or.Option <- function(value, alternative, ...) {
  if (inherits(value, "Some")) value$value else alternative
}

is_some.Option <- function(value, ...) inherits(value, "Some")

is_none.Option <- function(value, ...) inherits(value, "None")

# --- Factor ---

# Standard constructor: looks up `x` in `levels` and returns the matching
# 1-based index (delegates the bounds check to annotate_factor).
# `factor` is also a base-R name; without `.default`, generic_functions.R's
# auto-generated UseMethod stub would shadow it with no fallback method.
factor.default <- function(x, levels, ...) {
  idx <- match(x, levels)
  if (is.na(idx)) {
    stop(paste0("'", x, "' is not among Factor levels: [", paste(levels, collapse = ", "), "]"))
  }
  annotate_factor(idx, levels)
}

# Annotator: wraps an integer index as an R factor with the given levels.
# Validates that 1 <= x <= length(levels).
annotate_factor.default <- function(x, levels, ...) {
  if (x < 1L || x > length(levels)) {
    stop(paste0("index ", x, " out of bounds for Factor[", paste(levels, collapse = ", "), "]"))
  }
  structure(x, class = "factor", levels = levels)
}

# base::nlevels is a plain function (length(levels(x))), not S3-generic, so
# it has no registered nlevels.factor method for generic_functions.R's
# UseMethod stub to dispatch to. .default replicates base's own definition.
nlevels.default <- function(x, ...) length(levels(x))

# --- State ---
# Real shared mutable state, backed by an R environment (reference type).
# `version` auto-increments on every set()/update(). The value's type is
# checked by the type checker only: comparing class(value) between writes
# rejected well-typed programs, since values of one TypR type may carry
# different R classes (`State<int | char>`, tag unions, a bare "character"
# next to a tagged one).
#
# `state` is defined as `state.default` (not a plain function): the project
# build's generated R/generic_functions.R emits `state <- function(x, ...)
# UseMethod('state', x)` for every typed stdlib name, which would otherwise
# shadow a plain `state <- function(value) {...}` definition here. Dispatch
# on .default catches every input class, since the constructor accepts any T.
state.default <- function(value, ...) {
  e <- new.env(parent = emptyenv())
  e$value <- value
  e$version <- 0L
  structure(e, class = "State")
}

get.State <- function(s, ...) s$value

set.State <- function(s, value, ...) {
  s$value <- value
  s$version <- s$version + 1L
  invisible(NULL)
}

update.State <- function(s, f, ...) {
  set.State(s, f(s$value))
}

version.State <- function(s, ...) s$version

# Étape ③ (unification_arrays.md) : les tableaux d'éléments primitifs sont
# des vecteurs atomiques R nus. typr_collect est le collecteur commun de
# map : résultats tous scalaires « strippables » (atomiques, longueur 1, sans
# classe ou avec seulement le boxing transparent TypR) → vecteur atomique
# (unlist strip le boxing par élément), sinon typed_vec (records, valeurs à
# classe porteuse comme factor/alias opaques, éléments vecteurs). Helpers nus
# sans @signature (même statut que typed_vec/vec_apply/struct : jamais de
# stub UseMethod).
typr_scalar_strippable <- function(el) {
  if (!is.atomic(el) || length(el) != 1L) return(FALSE)
  cls <- attr(el, "class")
  is.null(cls) || all(cls %in% c(
    "Integer", "Number", "Character", "Boolean",
    "integer", "numeric", "character", "logical", "Any", "Generic"
  ))
}

typr_collect <- function(results, dim = NULL) {
  if (length(results) > 0L &&
      all(vapply(results, typr_scalar_strippable, logical(1))) &&
      length(unique(vapply(results, typeof, character(1)))) == 1L) {
    unlist(results, use.names = FALSE)
  } else if (is.null(dim)) {
    do.call(typed_vec, results)
  } else {
    structure(list(data = results), class = "typed_vec", typed_dim = dim)
  }
}

# map composite -> primitif : le type statique du résultat est un tableau
# atomique, la valeur doit suivre (étape ③).
map.typed_vec <- function(a, f, ...) {
  dims <- attr(a, "typed_dim")
  typr_collect(lapply(a$data, f), dim = if (length(dims) > 1) length(a) else dims)
}

map.default <- function(a, f, ...) {
  typr_collect(lapply(as.list(unclass(a)), f))
}

map.State <- function(s, f, ...) state(f(s$value))

filter.typed_vec <- function(a, f, ...) {
  kept <- Filter(f, a$data)
  dims <- attr(a, "typed_dim")
  structure(
    list(data = kept),
    class = "typed_vec",
    typed_dim = if (length(dims) > 1) c(length(kept), dims[-1]) else dims
  )
}

filter.default <- function(a, f, ...) {
  keep <- vapply(as.list(unclass(a)), function(el) isTRUE(all(unclass(f(el)))), logical(1))
  unclass(a)[keep]
}

# --- Eq / Ord (ord.ty) ---
# Atomic element arrays dispatch to base R's own (already S3-generic)
# unique()/sort() — real ordering/equality on int/num/char/bool at C speed.
# Composite (typed_vec) arrays call the element type's own eq()/compare(),
# resolved by ordinary S3 dispatch at each call, exactly like unique.Point
# would if it existed as a dedicated method.
#
# Same footgun as `length.default` above, generalized: `unique`/`sort` are
# themselves plain closure-based S3 generics in base R (`function(x, ...)
# UseMethod("unique")`), so calling `base::unique(a, ...)` from inside our
# OWN `unique.default` re-enters `UseMethod("unique")`, which (namespace
# qualification notwithstanding — S3 dispatch resolves by search path, not
# lexical scope) finds our shadowing `unique.default` again and recurses
# forever (confirmed with a minimal repro: "C stack usage ... too close to
# the limit"). Call the base *method* directly instead of the generic.
# eq()/compare() of the primitives. NA and NaN are neither equal to nor
# ordered against anything, so both functions refuse them instead of returning
# an NA that would break the declared bool/int result.
typr_check_ordered <- function(name, a, b) {
  if (anyNA(a) || anyNA(b)) {
    stop(name, "(): NA and NaN cannot be compared", call. = FALSE)
  }
}
eq.integer <- eq.numeric <- eq.character <- eq.logical <- function(a, b, ...) {
  typr_check_ordered("eq", a, b)
  unclass(a) == unclass(b)
}
compare.integer <- compare.numeric <- compare.character <- compare.logical <- function(a, b, ...) {
  typr_check_ordered("compare", a, b)
  as.integer((unclass(a) > unclass(b)) - (unclass(a) < unclass(b)))
}

# --- display / default_of / parse_as of the primitives (interfaces.ty) ---
display.integer <- display.numeric <- display.character <- display.logical <- function(a, ...) {
  paste0(unclass(a))
}
default_of.integer <- function(a, ...) 0L
default_of.numeric <- function(a, ...) 0
default_of.character <- function(a, ...) ""
default_of.logical <- function(a, ...) FALSE

# Build the `Option` value that `.Some(v)` / `.None` compile to.
typr_option <- function(value) {
  tag <- if (is.null(value)) list("None") else list("Some", value = value)
  structure(tag, class = c(tag[[1]], "Union0", "Union1", "Option", "Tag", "list", "Any"))
}
parse_as.integer <- function(witness, text, ...) {
  text <- unclass(text)
  value <- if (grepl("^[[:space:]]*[+-]?[0-9]+[[:space:]]*$", text)) {
    suppressWarnings(as.integer(text))
  } else {
    NA_integer_
  }
  typr_option(if (is.na(value)) NULL else value)
}
parse_as.numeric <- function(witness, text, ...) {
  value <- suppressWarnings(as.numeric(unclass(text)))
  typr_option(if (is.na(value)) NULL else value)
}
parse_as.character <- function(witness, text, ...) {
  typr_option(if (is.na(text)) NULL else unclass(text))
}
parse_as.logical <- function(witness, text, ...) {
  value <- switch(paste0(unclass(text)), "true" = , "TRUE" = TRUE, "false" = , "FALSE" = FALSE, NULL)
  typr_option(value)
}

unique.default <- function(a, ...) base:::unique.default(erase(a), ...)
sort.default <- function(a, ...) base:::sort.default(a, ...)

#' @title Invoke an implicit typeclass method (`eq`, `compare`, …) by name
#'
#' @description
#' `unique.typed_vec`/`sort.typed_vec` live in std.R, sourced by
#' `load_module.R` into their own isolated environment (`parent = baseenv()`)
#' — a project file that `@include`s std.R gets a one-way COPY of its
#' bindings into its own separate environment, so a bare `eq(...)` call from
#' inside a std.R-defined function can never see a user's `eq.Point` (defined
#' only in the project's own environment): the copy doesn't create a shared
#' scope, and the function's closure still points at std.R's own (unrelated)
#' environment.
#'
#' Simply *fetching* the `eq` generic stub via `get(..., envir = parent.frame())`
#' and calling it directly isn't enough either: `eq` itself is a `UseMethod`
#' stub (`function(x, ...) UseMethod("eq")`, from generic_functions.R, a
#' *third*, separately-isolated environment) — dispatching to `eq.Point`
#' happens inside *that* call, whose own calling context is then this
#' function's frame, not the original project caller, so the inner dispatch
#' still fails to find `eq.Point`. Evaluating the call expression itself
#' (`eval(as.call(...), envir = ...)`) inside the caller's environment fixes
#' this at every level: any `UseMethod` dispatch that happens *during* that
#' evaluation resolves against that environment's lexical chain, where the
#' project's own `eq.Point` (or `eq.<AnyType>`) is visible — confirmed with a
#' minimal repro mirroring load_module.R's three-environment split (std.R /
#' generic_functions.R / project file).
typr_call_method <- function(name, ...) {
  eval(as.call(c(as.name(name), list(...))), envir = parent.frame(2))
}

unique.typed_vec <- function(a, ...) {
  out <- list()
  for (el in a$data) {
    is_dup <- FALSE
    for (o in out) {
      if (isTRUE(typr_call_method("eq", el, o))) {
        is_dup <- TRUE
        break
      }
    }
    if (!is_dup) out[[length(out) + 1L]] <- el
  }
  structure(list(data = out), class = "typed_vec", typed_dim = length(out))
}

sort.typed_vec <- function(a, ...) {
  data <- a$data
  n <- length(data)
  if (n >= 2) {
    for (i in seq(2L, n)) {
      key <- data[[i]]
      j <- i - 1L
      while (j >= 1L && typr_call_method("compare", data[[j]], key) > 0L) {
        data[[j + 1L]] <- data[[j]]
        j <- j - 1L
      }
      data[[j + 1L]] <- key
    }
  }
  structure(list(data = data), class = "typed_vec", typed_dim = attr(a, "typed_dim"))
}

derive.State <- function(s, f, ...) state(f(s$value))

# --- Interop (Niveau 0) ---
# to_native: lowering récursif TypR→R plat à la frontière des packages R externes.
# from_native: lifting R natif→TypR piloté par un descripteur de type ("int","num","char","bool","Any").
# Ces fonctions sont la fondation du plan d'interop; elles ne modifient pas l'état TypR interne.

to_native <- function(x, ...) UseMethod("to_native")

to_native.default   <- function(x, ...) x
to_native.Integer   <- function(x, ...) as.integer(unclass(x))
to_native.Number    <- function(x, ...) as.numeric(unclass(x))
to_native.Character <- function(x, ...) as.character(unclass(x))
to_native.Boolean   <- function(x, ...) as.logical(unclass(x))

to_native.typed_vec <- function(x, ...) {
  if (length(x$data) == 0L) return(list())
  # lambda wrapper: keeps the closure chain so UseMethod can find to_native.* methods
  # when called via lapply in load_module's isolated environments (parent=baseenv)
  elems <- lapply(x$data, function(el) to_native(el))
  # Collapse to atomic vector when all elements share the same base storage type
  if (all(vapply(elems, is.atomic, logical(1))) &&
      length(unique(vapply(elems, typeof, character(1)))) == 1L) {
    do.call(c, elems)
  } else {
    elems
  }
}

# Handles records (class c("T","list")) and Tag variants not matched by a more specific method.
to_native.list <- function(x, ...) {
  # lambda wrapper: keeps the closure chain so UseMethod can find to_native.* methods
  # when called via lapply in load_module's isolated environments (parent=baseenv)
  result <- lapply(unclass(x), function(el) to_native(el))
  class(result) <- NULL
  result
}

to_native.Some  <- function(x, ...) to_native(x$value)
to_native.None  <- function(x, ...) NULL
to_native.State <- function(x, ...) to_native(get.State(x))

# --- Erasure at the native boundary (RFC erasure-at-the-native-boundary) ---
# erase: removes TypR's own S3 tags and `typed_dim`, recursively in lists, and keeps every
# other class (factor, data.frame, Date, R6, S4...). It only removes tags, it never changes the
# shape: unwrapping Option / typed_vec stays the job of `to_native`.
# `.typr_registry` is a registry: the base tags are declared here, the generated types.R appends
# the project's own.
# The registry lives in an environment: `load_module` evaluates each file in its own environment
# and copies bindings across, so a plain vector extended by types.R would stay invisible to `erase`.
.typr_registry <- new.env(parent = emptyenv())
.typr_registry$tags <- c("Integer", "Number", "Character", "Boolean", "Any", "Generic",
                         "Tag", "Tuple", "Option", "Some", "None")
.typr_register_tags <- function(tags) {
  .typr_registry$tags <- union(.typr_registry$tags, tags)
  invisible(NULL)
}

erase <- function(x) {
  # S4 objects, environments (R6...) and functions carry no TypR tag: leave them untouched.
  if (isS4(x) || is.environment(x) || is.function(x)) return(x)
  cl <- oldClass(x)
  if (is.list(x)) {
    if (is.data.frame(x)) return(x)
    oldClass(x) <- NULL
    for (i in seq_along(x)) { e <- x[[i]]; if (!is.null(e)) x[[i]] <- erase(e) }
  } else if (is.null(cl)) {
    return(x)
  }
  attr(x, "typed_dim") <- NULL
  cl <- cl[!(cl %in% .typr_registry$tags)]
  # what is left may be the implicit class ("integer", "list"...): drop it
  if (length(cl) && all(cl %in% c(typeof(x), mode(x), "list", "numeric"))) cl <- NULL
  oldClass(x) <- cl
  x
}

from_native <- function(x, ...) UseMethod("from_native")

# type_desc: "int" | "num" | "char" | "bool" | "Any" (default = identity)
from_native.default <- function(x, type_desc = "Any", ...) {
  if (is.null(x)) return(NULL)
  switch(type_desc,
    "int"  = Integer(as.integer(x)),
    "num"  = Number(as.numeric(x)),
    "char" = Character(as.character(x)),
    "bool" = Boolean(as.logical(x)),
    x
  )
}

# Typed lifting helpers: convert a plain R value to a specific TypR type.
# These are the idiomatic way to bring native R values into TypR-typed code.
from_int  <- function(x, ...) UseMethod("from_int")
from_num  <- function(x, ...) UseMethod("from_num")
from_char <- function(x, ...) UseMethod("from_char")
from_bool <- function(x, ...) UseMethod("from_bool")

from_int.default  <- function(x, ...) Integer(as.integer(x))
from_num.default  <- function(x, ...) Number(as.numeric(x))
from_char.default <- function(x, ...) Character(as.character(x))
from_bool.default <- function(x, ...) Boolean(as.logical(x))

# --- Interop (Niveau 2) ---
# from_nullable / to_nullable: bridge between R NULL and TypR Option<T>.
# Use from_nullable when an @extern function may return NULL to represent absence.
# Use to_nullable when passing an Option<T> to an external function expecting NULL.

from_nullable <- function(x, ...) UseMethod("from_nullable")
from_nullable.default <- function(x, ...) {
  if (is.null(x))
    structure(list("None"), class = c("None", "Option", "Tag", "list"))
  else
    structure(list("Some", value = x), class = c("Some", "Option", "Tag", "list"))
}

to_nullable <- function(x, ...) UseMethod("to_nullable")
to_nullable.Option <- function(x, ...) if (inherits(x, "Some")) x$value else NULL
to_nullable.default <- function(x, ...) x

# Foreign: identity function that serves as the runtime root for opaque Foreign<T> aliases.
# `type DataFrame <- Foreign<Any>` compiles to `DataFrame <- Foreign` in R, so calling
# `DataFrame(x)` returns `x` unchanged — native R objects (data.frame, R6, S4, etc.)
# pass through without boxing. to_native.default already handles Foreign values correctly.
Foreign <- function(x, ...) x
