#' @include std.R
#' @include generic_functions.R
#' @include types.R

validate_Age <- function(x) {
  if (!inherits(x, "integer")) {
    typr_fail(
      "Age",
      "",
      "wrong_class",
      "integer",
      class(x)[1],
      "Validation failed for type Age: value must be of class integer"
    )
  }
  if (anyNA(x)) {
    typr_fail(
      "Age",
      "",
      "na",
      "integer",
      "NA",
      "Validation failed for type Age: value must not contain NA"
    )
  }
  typr_check_refinement(
    "Age",
    "",
    ">= 0",
    "Validation failed for type Age: value",
    typr_refine_value(x, 0, FALSE, Inf, FALSE, "validate_Age"),
    x
  )
  x
}

#! coerce
Profile <- function(age, tags, .spread = NULL) {
  explicit <- list()
  if (!missing(age)) {
    explicit[["age"]] <- age
  }
  if (!missing(tags)) {
    explicit[["tags"]] <- tags
  }
  x <- typr_spread_record(explicit, .spread)
  as.Profile(x)
}
as.Profile <- function(x) {
  if (!inherits(x, "Profile")) {
    class(x) <- c("Profile", "list")
  }
  x <- validate_Profile(x)
  x <- typr_validate(x)
  x
}
validate_Profile <- function(x) {
  required_fields <- c("age", "tags")
  missing_fields <- setdiff(required_fields, names(x))
  if (length(missing_fields) > 0) {
    missing <- missing_fields[[1]]
    message <- paste0(
      "Validation failed for type Profile: missing fields: ",
      paste(missing_fields, collapse = ", ")
    )
    typr_fail("Profile", missing, "missing_field", missing, "missing", message)
  }
  if (!inherits(x[["age"]], "integer")) {
    typr_fail(
      "Profile",
      "age",
      "wrong_class",
      "integer",
      class(x[["age"]])[1],
      "Validation failed for type Profile: field 'age' must be of class integer"
    )
  }
  if (anyNA(x[["age"]])) {
    typr_fail(
      "Profile",
      "age",
      "na",
      "integer",
      "NA",
      "Validation failed for type Profile: field 'age' must not contain NA"
    )
  }
  typr_check_refinement(
    "Profile",
    "age",
    ">= 0",
    "Validation failed for type Profile: field 'age'",
    typr_refine_value(x[["age"]], 0, FALSE, Inf, FALSE, "validate_Profile"),
    x[["age"]]
  )
  v1 <- typr_atomic(x[["tags"]])
  if (length(v1) > 0) {
    if (
      !(is.integer(v1) ||
        (is.numeric(v1) && all(v1 == trunc(v1), na.rm = TRUE)))
    ) {
      typr_fail(
        "Profile",
        "tags",
        "wrong_class",
        "integer",
        class(v1)[1],
        "Validation failed for type Profile: field 'tags' must be of class integer"
      )
    }
    if (anyNA(v1)) {
      typr_fail(
        "Profile",
        "tags",
        "na",
        "integer",
        "NA",
        "Validation failed for type Profile: field 'tags' must not contain NA"
      )
    }
    typr_check_refinement(
      "Profile",
      "tags",
      ">= 0",
      "Validation failed for type Profile: field 'tags'",
      typr_refine_value(v1, 0, FALSE, Inf, FALSE, "validate_Profile"),
      v1
    )
  }
  x
}
coerce_Profile <- function(x) {
  if (!is.null(x[["age"]]) && !is.na(x[["age"]][1])) {
    x[["age"]] <- typr_coerce_int(x[["age"]], "Profile", "age")
  }
  if (!is.null(x[["tags"]]) && !is.na(x[["tags"]][1])) {
    x[["tags"]] <- typr_coerce_each(
      x[["tags"]],
      typr_coerce_int,
      "Profile",
      "tags"
    )
  }
  as.Profile(x)
}
