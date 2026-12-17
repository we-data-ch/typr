//! The generated `validate_<Type>` functions, run by a real R on values shaped
//! like parsed JSON. Skipped when `Rscript` is not on the PATH.

use std::fs;
use std::process::Command;

const TYPES: &str = r#"
@pub
type Role <- "admin" | "user";
#! coerce
@pub
type Address <- list { city: char };
type Sale <- list {
  cat: "a" | "b",
  qty: int & (> 0),
  tags: [char] & length(> 0),
  price: num | na,
  address: Address,
  others: [Address]
};
type Sales <- dataframe[#N]{ qty: int & (> 0), cat: "a" | "b", price: num | na, address: Address };
type Age <- int & (>= 0);
#! coerce
@pub
type Profile <- list { age: Age, tags: [Age] };
"#;

/// `(label, R expression, expected message fragment; empty when accepted)`
const CHECKS: &[(&str, &str, &str)] = &[
    ("valid", "as.Sale(sale())", ""),
    ("whole num", "as.Sale(sale(price = 3L))", ""),
    ("na price", "as.Sale(sale(price = NA))", ""),
    ("typed_vec tags", "as.Sale(sale(tags = typed_vec('x', 'y')))", ""),
    ("no other", "as.Sale(sale(others = list()))", ""),
    (
        "others as frame",
        "as.Sale(sale(others = data.frame(city = c('a', 'b'))))",
        "",
    ),
    (
        "refinement",
        "as.Sale(sale(qty = -2L))",
        "field 'qty': Type refinement violation at validate_Sale: value -2",
    ),
    (
        "na",
        "as.Sale(sale(qty = NA_integer_))",
        "field 'qty' must not contain NA",
    ),
    (
        "class",
        "as.Sale(sale(qty = 1.5))",
        "field 'qty' must be of class integer",
    ),
    (
        "enum",
        "as.Sale(sale(cat = 'z'))",
        "field 'cat' must be one of \"a\", \"b\", got \"z\"",
    ),
    (
        "empty tags",
        "as.Sale(sale(tags = list()))",
        "field 'tags': Type refinement violation",
    ),
    (
        "na tag",
        "as.Sale(sale(tags = c('a', NA)))",
        "field 'tags' must not contain NA",
    ),
    (
        "price",
        "as.Sale(sale(price = 'x'))",
        "field 'price' must be of class numeric",
    ),
    (
        "nested",
        "as.Sale(sale(address = list(city = 1)))",
        "field 'address$city' must be of class character",
    ),
    (
        "nested missing",
        "as.Sale(sale(address = 'x'))",
        "field 'address' is missing fields: city",
    ),
    (
        "element",
        "as.Sale(sale(others = list(list(city = 'a'), list(city = 2))))",
        "field 'others$city' must be of class character",
    ),
    ("frame", "as.Sales(sales(c(1L, 2L)))", ""),
    (
        "frame value",
        "as.Sales(sales(c(1L, 0L)))",
        "column 'qty': Type refinement violation at validate_Sales: value 0",
    ),
    (
        "frame na",
        "as.Sales(sales(c(1L, NA)))",
        "column 'qty' must not contain NA",
    ),
];

#[test]
fn generated_validators_accept_and_reject() {
    if Command::new("Rscript").arg("--version").output().is_err() {
        eprintln!("Rscript not found: skipped");
        return;
    }
    let dir = std::env::temp_dir().join(format!("typr_validators_{}", std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    fs::write(dir.join("sales.ty"), TYPES).unwrap();
    let build = Command::new(env!("CARGO_BIN_EXE_typr"))
        .args(["build", "sales.ty"])
        .current_dir(&dir)
        .env("TYPR_SKIP_R_DEPS_CHECK", "1")
        .output()
        .expect("failed to run typr binary");
    assert!(build.status.success(), "{}", String::from_utf8_lossy(&build.stdout));

    let mut script = fs::read_to_string(dir.join("sales.R")).unwrap();
    script.push_str(
        r#"
source("std.R")
validate <- function(x, ...) x
sale <- function(...) {
  x <- list(cat = "a", qty = 3L, tags = "t", price = 1.5,
            address = list(city = "Lyon"), others = list(list(city = "x")))
  changes <- list(...)
  x[names(changes)] <- changes
  x
}
sales <- function(qty) {
  x <- data.frame(qty = qty, cat = "a", price = NA)
  x$address <- data.frame(city = rep("x", length(qty)))
  x
}
report <- function(label, expr) {
  message <- tryCatch({ expr; "" }, error = conditionMessage)
  cat(label, "=>", message, "\n")
}
"#,
    );
    for (label, expression, _) in CHECKS {
        script.push_str(&format!("report(\"{label}\", {expression})\n"));
    }
    script.push_str(
        r#"
role_error <- tryCatch(validate_Role("guest"), typr_validation_error = function(e) e)
cat("role-kind =>", role_error$kind, "\n")
cat("role-path =>", role_error$path, "\n")
age_expected <- tryCatch(validate_Age(-1L), typr_validation_error = function(e) e$expected)
cat("age-expected =>", age_expected, "\n")
age_message <- tryCatch(validate_Age(-1L), error = conditionMessage)
cat("age-message =>", age_message, "\n")
p_good <- coerce_Profile(list(age = 3, tags = list(1, 2)))
cat("p-age =>", typeof(p_good$age), "\n")
cat("p-tags =>", typeof(p_good$tags), paste(p_good$tags, collapse = ","), "\n")
p_empty <- coerce_Profile(list(age = 3L, tags = character(0)))
cat("p-empty =>", typeof(p_empty$tags), length(p_empty$tags), "\n")
p_list <- coerce_Profile(list(age = 3L, tags = list("1", "2")))
cat("p-list =>", typeof(p_list$tags), paste(p_list$tags, collapse = ","), "\n")
p_bad <- tryCatch(coerce_Profile(list(age = 3L, tags = c("1", "x"))), typr_cannot_convert_error = function(e) e)
cat("p-bad-kind =>", p_bad$kind, "\n")
cat("p-bad-path =>", p_bad$path, "\n")
p_error <- tryCatch(coerce_Profile(list(age = 3.5, tags = list(1))), typr_cannot_convert_error = function(e) e)
cat("p-error-kind =>", p_error$kind, "\n")
cat("p-error-path =>", p_error$path, "\n")
cat("p-error-expected =>", p_error$expected, "\n")
"#,
    );
    fs::write(dir.join("check.R"), script).unwrap();
    let run = Command::new("Rscript")
        .arg("check.R")
        .current_dir(&dir)
        .output()
        .expect("failed to run Rscript");
    let stdout = String::from_utf8_lossy(&run.stdout);
    assert!(
        run.status.success(),
        "{}\n{}",
        String::from_utf8_lossy(&run.stderr),
        String::from_utf8_lossy(&run.stdout)
    );

    for (label, _, expected) in CHECKS {
        let line = stdout
            .lines()
            .find(|l| l.starts_with(&format!("{label} =>")))
            .unwrap_or_else(|| panic!("no result for {label}:\n{stdout}"));
        let message = line.split_once("=>").unwrap().1.trim();
        if expected.is_empty() {
            assert_eq!(message, "", "{label} should be accepted");
        } else {
            assert!(message.contains(expected), "{label}: got `{message}`");
        }
    }
    assert!(
        stdout.contains("role-kind => not_in_set"),
        "missing role kind:\n{stdout}"
    );
    assert!(stdout.contains("role-path =>"), "missing role path:\n{stdout}");
    assert!(
        stdout.contains("age-expected => >= 0"),
        "missing age expected:\n{stdout}"
    );
    assert!(
        stdout.contains("age-message => Validation failed for type Age: value -1"),
        "missing bare value message:\n{stdout}"
    );
    assert!(
        stdout.contains("p-age => integer"),
        "refined alias not coerced:\n{stdout}"
    );
    assert!(
        stdout.contains("p-tags => integer 1,2"),
        "array elements not coerced:\n{stdout}"
    );
    assert!(
        stdout.contains("p-empty => character 0"),
        "empty array changed:\n{stdout}"
    );
    assert!(
        stdout.contains("p-list => integer 1,2"),
        "list input not coerced:\n{stdout}"
    );
    assert!(
        stdout.contains("p-bad-kind => cannot_convert"),
        "bad array element kind missing:\n{stdout}"
    );
    assert!(
        stdout.contains("p-bad-path => tags[2]"),
        "bad array element path wrong:\n{stdout}"
    );
    assert!(
        stdout.contains("p-error-kind => cannot_convert"),
        "wrong coercion kind:\n{stdout}"
    );
    assert!(stdout.contains("p-error-path => age"), "wrong coercion path:\n{stdout}");
    assert!(
        stdout.contains("p-error-expected => integer"),
        "wrong coercion expected:\n{stdout}"
    );
    let _ = fs::remove_dir_all(&dir);
}
