//! Regression tests for bugs.md B-01 (tuple arity), B-02 (parameter
//! contravariance), B-03 (full subtyping inside function types) and B-06
//! (occurs check across generic families).

use typr_core::parsing::parse_from_string;
use typr_core::{typing_with_errors, Context};

fn ok(source: &str) -> bool {
    let ast = parse_from_string(source, "test.ty");
    !typing_with_errors(&Context::default(), &ast).has_errors()
}

#[test]
fn b01_tuple_arity_is_checked_both_ways() {
    assert!(!ok(
        "let f <- fn(): tuple{int, int} { :{1, 2} };\nlet x: tuple{int, int, int} <- f();"
    ));
    assert!(!ok(
        "let f <- fn(): tuple{int} { :{1} };\nlet x: tuple{int, int} <- f();"
    ));
    assert!(ok(
        "let f <- fn(): tuple{int, int} { :{1, 2} };\nlet x: tuple{int, int} <- f();"
    ));
}

#[test]
fn b02_function_parameters_are_contravariant() {
    // `g` promises to accept anything, `f` only takes `int`: unsound.
    assert!(!ok("let f <- fn(x: int): int { x };\nlet g: (Any) -> int <- f;"));
    // The reverse is the safe direction.
    assert!(ok("let f <- fn(x: Any): int { 1 };\nlet g: (int) -> int <- f;"));
}

#[test]
fn b03_function_return_uses_record_width() {
    assert!(ok(
        "let f <- fn(): list{a: int, b: char} { :{a = 1, b = \"x\"} };\nlet g: () -> list{a: int} <- f;"
    ));
    assert!(!ok(
        "let f <- fn(): list{a: int} { :{a = 1} };\nlet g: () -> list{a: int, b: char} <- f;"
    ));
}

// Decision 0051: the same rule holds for a function passed to a call.

const ANIMALS: &str = r#"
type Animal <- list { name: char };
type Dog <- list { name: char, age: int };
let fa <- fn(a: Animal): Dog { :{ name = a$name, age = 1 } };
let fd <- fn(d: Dog): Animal { :{ name = d$name } };
let animal: Animal <- :{ name = "r" };
let dog: Dog <- :{ name = "r", age = 2 };
let gen <- fn(x: T, f: (T) -> U): U { f(x) };
let gen_first <- fn(f: (T) -> U, x: T): U { f(x) };
"#;

fn animals_ok(source: &str) -> bool {
    ok(&format!("{ANIMALS}{source}"))
}

#[test]
fn callback_parameters_are_contravariant_at_a_call() {
    let on_dog = "let ap <- fn(d: Dog, f: (Dog) -> Animal): Animal { f(d) };";
    assert!(animals_ok(&format!("{on_dog}\nlet r <- ap(dog, fa);")));
    assert!(animals_ok(&format!("{on_dog}\nlet r <- ap(dog, fd);")));
    let on_animal = "let ap <- fn(a: Animal, f: (Animal) -> Animal): Animal { f(a) };";
    assert!(!animals_ok(&format!("{on_animal}\nlet r <- ap(animal, fd);")));
}

#[test]
fn callback_return_is_covariant_at_a_call() {
    let ap = "let ap <- fn(x: int, f: (int) -> int): int { f(x) };";
    assert!(!ok(&format!(
        "{ap}\nlet g <- fn(x: int): num {{ 1.0 }};\nlet r <- ap(1, g);"
    )));
    let narrow = "let ap <- fn(d: Dog, f: (Dog) -> Animal): Animal { f(d) };\nlet g <- fn(d: Dog): Dog { d };";
    assert!(animals_ok(&format!("{narrow}\nlet r <- ap(dog, g);")));
}

#[test]
fn callback_arity_is_checked_at_a_call() {
    let ap = "let ap <- fn(x: int, f: (int) -> int): int { f(x) };";
    assert!(!ok(&format!(
        "{ap}\nlet g <- fn(a: int, b: int): int {{ a }};\nlet r <- ap(1, g);"
    )));
}

#[test]
fn callback_generics_follow_the_other_arguments() {
    assert!(animals_ok("let r: Dog <- gen(dog, fa);"));
    assert!(animals_ok("let r: Dog <- gen_first(fa, dog);"));
    assert!(!animals_ok("let r <- gen(animal, fd);"));
    assert!(!animals_ok("let r <- gen_first(fd, animal);"));
}
