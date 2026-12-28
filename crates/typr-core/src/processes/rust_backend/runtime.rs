// The TypR runtime for the `rust` target (rfcs/0032-compilation-targets.md §2, Step 4): vectors
// with R's recycling rule, R-style printing, `State<T>`. It has no dependency, so a generated
// project builds offline; the backend inlines this file into `main.rs` as `mod typr_rt`.
// (The RFC plans a `typr_rt` crate. Nothing here depends on being inlined, so the move is
// mechanical when a second consumer needs it.)
use std::cell::RefCell;
use std::rc::Rc;

// ---- printing ---------------------------------------------------------------------------------

/// How one vector element prints. `left` elements are padded on the right (R left-aligns
/// character vectors), the others on the left.
pub trait Elem: Clone {
    fn cell(&self) -> String;
    fn left() -> bool {
        false
    }
    /// R's name for the empty vector of this type.
    fn empty() -> &'static str {
        "list()"
    }
    /// The cells of a whole vector. Doubles override it: R prints them with one common number
    /// of decimals (`1.50 2.00 3.25`).
    fn cells(xs: &[Self]) -> Vec<String> {
        xs.iter().map(|x| x.cell()).collect()
    }
}

pub trait Show {
    fn show(&self) -> String;
}

/// The significant digits (at most 7) a finite `x` needs, and its decimal exponent.
fn sig_digits(x: f64) -> (i32, i32) {
    if x == 0.0 {
        return (1, 0);
    }
    let s = format!("{:.6e}", x.abs());
    let (mant, exp) = s.split_once('e').unwrap();
    let digits = mant.replace('.', "");
    let digits = digits.trim_end_matches('0');
    (digits.len().max(1) as i32, exp.parse().unwrap_or(0))
}

/// Decimals R shows for a set of numbers: enough for the one that needs the most (R prints a
/// whole vector with a common number of decimals).
fn decimals(xs: &[f64]) -> usize {
    xs.iter()
        .filter(|x| x.is_finite())
        .map(|&x| {
            let (sig, exp) = sig_digits(x);
            (sig - 1 - exp).max(0) as usize
        })
        .max()
        .unwrap_or(0)
}

fn fmt_special(x: f64) -> Option<String> {
    if x.is_nan() {
        Some("NaN".to_string())
    } else if x.is_infinite() {
        Some(if x > 0.0 { "Inf" } else { "-Inf" }.to_string())
    } else {
        None
    }
}

fn fmt_num(x: f64) -> String {
    fmt_special(x).unwrap_or_else(|| format!("{:.*}", decimals(&[x]), x))
}

impl Elem for i32 {
    fn cell(&self) -> String {
        self.to_string()
    }
    fn empty() -> &'static str {
        "integer(0)"
    }
}
impl Elem for f64 {
    fn cell(&self) -> String {
        fmt_num(*self)
    }
    fn empty() -> &'static str {
        "numeric(0)"
    }
    fn cells(xs: &[f64]) -> Vec<String> {
        let d = decimals(xs);
        xs.iter().map(|&x| fmt_special(x).unwrap_or_else(|| format!("{:.*}", d, x))).collect()
    }
}
impl Elem for bool {
    fn cell(&self) -> String {
        if *self { "TRUE" } else { "FALSE" }.to_string()
    }
    fn empty() -> &'static str {
        "logical(0)"
    }
}
impl Elem for String {
    fn cell(&self) -> String {
        format!("{:?}", self)
    }
    fn left() -> bool {
        true
    }
    fn empty() -> &'static str {
        "character(0)"
    }
}
impl<T: Elem> Elem for Option<T> {
    fn cell(&self) -> String {
        match self {
            Some(x) => x.cell(),
            None => "NA".to_string(),
        }
    }
    fn left() -> bool {
        T::left()
    }
    fn empty() -> &'static str {
        T::empty()
    }
    fn cells(xs: &[Option<T>]) -> Vec<String> {
        let present: Vec<T> = xs.iter().flatten().cloned().collect();
        let mut shown = T::cells(&present).into_iter();
        xs.iter().map(|x| if x.is_some() { shown.next().unwrap() } else { "NA".to_string() }).collect()
    }
}

impl Show for i32 {
    fn show(&self) -> String {
        format!("[1] {}", self.cell())
    }
}
impl Show for f64 {
    fn show(&self) -> String {
        format!("[1] {}", self.cell())
    }
}
impl Show for bool {
    fn show(&self) -> String {
        format!("[1] {}", self.cell())
    }
}
impl Show for String {
    fn show(&self) -> String {
        format!("[1] {}", self.cell())
    }
}
impl Show for () {
    fn show(&self) -> String {
        "NULL".to_string()
    }
}
impl<T: Elem> Show for Option<T> {
    fn show(&self) -> String {
        format!("[1] {}", self.cell())
    }
}

const WIDTH: usize = 80;

/// `print` of an atomic vector, as R does it: `[1] ...`, one common field width, lines wrapped at
/// 80 columns and labelled with the index of their first element.
fn show_cells(cells: &[String], left: bool) -> String {
    let w = cells.iter().map(|c| c.chars().count()).max().unwrap_or(0);
    let label_w = format!("[{}]", cells.len()).len();
    let per_line = ((WIDTH - label_w) / (w + 1)).max(1);
    let mut out = Vec::new();
    for (n, chunk) in cells.chunks(per_line).enumerate() {
        let label = format!("[{}]", n * per_line + 1);
        let mut line = format!("{:>1$}", label, label_w);
        for c in chunk {
            let pad = w - c.chars().count();
            line.push(' ');
            if left {
                line.push_str(c);
                line.push_str(&" ".repeat(pad));
            } else {
                line.push_str(&" ".repeat(pad));
                line.push_str(c);
            }
        }
        out.push(if left { line.trim_end().to_string() } else { line });
    }
    out.join("\n")
}

pub fn print<T: Show>(x: T) {
    println!("{}", x.show());
}

// ---- vectors ----------------------------------------------------------------------------------

/// `[#N, T]`: a sequence with 1-based indexing and copy-on-modify semantics (a clone shares the
/// storage until someone writes through `Rc::make_mut`, which is R's rule).
#[derive(Debug, Clone, PartialEq)]
pub struct Vector<T>(Rc<Vec<T>>);

impl<T> Vector<T> {
    pub fn new(v: Vec<T>) -> Self {
        Vector(Rc::new(v))
    }
    pub fn len(&self) -> usize {
        self.0.len()
    }
}

impl<T: Clone> Vector<T> {
    pub fn to_vec(&self) -> Vec<T> {
        (*self.0).clone()
    }
    pub fn iter(&self) -> std::vec::IntoIter<T> {
        self.to_vec().into_iter()
    }
    pub fn map<U, F: Fn(T) -> U>(&self, f: F) -> Vector<U> {
        Vector::new(self.0.iter().cloned().map(f).collect())
    }
    /// `v[i]`: 1-based. Out of range is an error: `int` and `num` never hold `NA`, so the `NA`
    /// that R returns here would break the type.
    pub fn at(&self, i: i32) -> T {
        if i >= 1 && (i as usize) <= self.0.len() {
            self.0[i as usize - 1].clone()
        } else {
            panic!("subscript out of bounds")
        }
    }
    /// `v[is]`: the elements at the given positions.
    pub fn select(&self, is: &Vector<i32>) -> Vector<T> {
        Vector::new(is.0.iter().map(|&i| self.at(i)).collect())
    }
}

pub fn scalar<T: Clone>(x: T) -> Vector<T> {
    Vector::new(vec![x])
}

/// Element-wise `f`, with R's recycling rule: the result has the longer length, the shorter
/// operand is repeated, and unequal lengths that do not divide get a warning.
pub fn zip_with<A: Clone, B: Clone, C>(a: &Vector<A>, b: &Vector<B>, f: impl Fn(A, B) -> C) -> Vector<C> {
    let (n, m) = (a.len(), b.len());
    if n == 0 || m == 0 {
        return Vector::new(Vec::new());
    }
    let len = n.max(m);
    if len % n != 0 || len % m != 0 {
        eprintln!("Warning message:\n  longer object length is not a multiple of shorter object length");
    }
    Vector::new((0..len).map(|i| f(a.0[i % n].clone(), b.0[i % m].clone())).collect())
}

pub fn vnot(a: &Vector<bool>) -> Vector<bool> {
    a.map(|x| !x)
}

pub fn length<T: Clone>(v: Vector<T>) -> i32 {
    v.len() as i32
}

pub fn sum_i(v: Vector<i32>) -> i32 {
    v.iter().fold(0, add_i)
}

pub fn sum_n(v: Vector<f64>) -> f64 {
    v.iter().sum()
}

pub fn vmap<T: Clone, U>(v: Vector<T>, f: Rc<dyn Fn(T) -> U>) -> Vector<U> {
    v.map(|x| f(x))
}

pub fn filter<T: Clone>(v: Vector<T>, f: Rc<dyn Fn(T) -> bool>) -> Vector<T> {
    Vector::new(v.iter().filter(|x| f(x.clone())).collect())
}

/// Left fold without an initial value; an empty vector is an error, as on `r`.
pub fn reduce<T: Clone>(v: Vector<T>, f: Rc<dyn Fn(T, T) -> T>) -> T {
    let mut it = v.iter();
    let first = it.next().unwrap_or_else(|| panic!("Cannot reduce empty vector without initial value"));
    it.fold(first, |acc, x| f(acc, x))
}

pub fn fold<T: Clone, U>(v: Vector<T>, init: U, f: Rc<dyn Fn(U, T) -> U>) -> U {
    v.iter().fold(init, |acc, x| f(acc, x))
}

pub fn extend<T: Clone>(v: Vector<T>, x: T) -> Vector<T> {
    let mut items = v.to_vec();
    items.push(x);
    Vector::new(items)
}

/// `set_at(v, i, x)`: a copy of `v` with the element at 1-based `i` replaced. Out of range is an
/// error, as for `v[i]`: R's `replace` would grow the vector and pad it with `NA`.
pub fn set_at<T: Clone>(v: Vector<T>, i: i32, x: T) -> Vector<T> {
    let mut items = v.to_vec();
    if i < 1 || (i as usize) > items.len() {
        panic!("subscript out of bounds")
    }
    items[i as usize - 1] = x;
    Vector::new(items)
}

/// `stop(msg)`: an uncaught error stops the program with its message (the portable meaning, §2).
pub fn stop(msg: String) {
    panic!("{}", msg)
}

// ---- refinements -----------------------------------------------------------------------------

/// What a value-refinement looks at: a scalar, or every element of a vector.
pub trait Measured {
    fn measured(&self) -> Vec<f64>;
}
impl Measured for i32 {
    fn measured(&self) -> Vec<f64> {
        vec![*self as f64]
    }
}
impl Measured for f64 {
    fn measured(&self) -> Vec<f64> {
        vec![*self]
    }
}
impl<T: Measured + Clone> Measured for Vector<T> {
    fn measured(&self) -> Vec<f64> {
        self.to_vec().iter().flat_map(|x| x.measured()).collect()
    }
}

fn within(x: f64, lo: f64, lo_open: bool, hi: f64, hi_open: bool) -> bool {
    (if lo_open { x > lo } else { x >= lo }) && (if hi_open { x < hi } else { x <= hi })
}

/// R's `format()` of a bound: `0`, `2.5`, `Inf`.
fn fmt_bound(x: f64) -> String {
    fmt_special(x).unwrap_or_else(|| format!("{x}"))
}

fn interval(lo: f64, lo_open: bool, hi: f64, hi_open: bool) -> String {
    format!(
        "{}{}, {}{}",
        if lo_open || lo.is_infinite() { "(" } else { "[" },
        fmt_bound(lo),
        fmt_bound(hi),
        if hi_open || hi.is_infinite() { ")" } else { "]" }
    )
}

/// `typr_refine_value`: every element must lie in the interval, else the program stops. The value
/// comes back unchanged, so the call slots into any expression.
pub fn refine_value<T: Measured>(x: T, lo: f64, lo_open: bool, hi: f64, hi_open: bool, loc: &str) -> T {
    if let Some(bad) = x.measured().into_iter().find(|v| !within(*v, lo, lo_open, hi, hi_open)) {
        panic!(
            "Type refinement violation at {loc}: value {} is out of bounds {}",
            fmt_bound(bad),
            interval(lo, lo_open, hi, hi_open)
        );
    }
    x
}

/// `typr_refine_length` / `typr_refine_length_range`.
pub fn refine_length<T: Clone>(x: Vector<T>, lo: f64, lo_open: bool, hi: f64, hi_open: bool, loc: &str) -> Vector<T> {
    let n = x.len();
    if !within(n as f64, lo, lo_open, hi, hi_open) {
        if lo == hi {
            panic!("Type refinement violation at {loc}: expected length {}, got {n}", fmt_bound(lo));
        }
        panic!(
            "Type refinement violation at {loc}: length {n} is out of bounds {}",
            interval(lo, lo_open, hi, hi_open)
        );
    }
    x
}

pub fn starts_with(a: String, b: String) -> bool {
    a.starts_with(b.as_str())
}

pub fn ends_with(a: String, b: String) -> bool {
    a.ends_with(b.as_str())
}

pub fn contains(a: String, b: String) -> bool {
    b.contains(a.as_str())
}

/// `join(v, sep)`: R's `paste(v, collapse = sep)`.
pub fn join(v: Vector<String>, sep: String) -> String {
    v.to_vec().join(sep.as_str())
}

/// `split(s, sep)`: R's `strsplit(s, sep, fixed = TRUE)[[1]]` — literal separator
/// (never a regex), splitting into characters when `sep` is empty. Like R, `""`
/// yields an empty vector and a trailing separator does not produce a trailing
/// empty part.
pub fn split(s: String, sep: String) -> Vector<String> {
    if s.is_empty() {
        return Vector::new(Vec::new());
    }
    let parts = if sep.is_empty() {
        s.chars().map(|c| c.to_string()).collect()
    } else {
        let mut v: Vec<String> = s.split(sep.as_str()).map(str::to_string).collect();
        if s.ends_with(sep.as_str()) && v.last().is_some_and(|p| p.is_empty()) {
            v.pop();
        }
        v
    };
    Vector::new(parts)
}

/// `a:b`, `seq(a, b, 1)`.
pub fn seq(from: i32, to: i32, by: i32) -> Vector<i32> {
    assert!(by != 0, "invalid '(to - from)/by' in seq(.)");
    let mut v = Vec::new();
    let mut x = from as i64;
    while (by > 0 && x <= to as i64) || (by < 0 && x >= to as i64) {
        v.push(x as i32);
        x += by as i64;
    }
    Vector::new(v)
}

impl<T: Elem> Show for Vector<T> {
    fn show(&self) -> String {
        if self.0.is_empty() {
            return T::empty().to_string();
        }
        show_cells(&T::cells(&self.0), T::left())
    }
}

// ---- State<T> ---------------------------------------------------------------------------------

/// `State<T>`: a shared mutable cell. Copies of the handle see the same value, as the R
/// environment does. `version` counts the writes.
#[derive(Debug)]
pub struct State<T>(Rc<RefCell<(T, i32)>>);

impl<T> Clone for State<T> {
    fn clone(&self) -> Self {
        State(Rc::clone(&self.0))
    }
}
impl<T: PartialEq> PartialEq for State<T> {
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.0, &other.0)
    }
}

pub fn state<T>(value: T) -> State<T> {
    State(Rc::new(RefCell::new((value, 0))))
}
pub fn get<T: Clone>(s: State<T>) -> T {
    s.0.borrow().0.clone()
}
pub fn set<T>(s: State<T>, value: T) {
    let mut c = s.0.borrow_mut();
    c.0 = value;
    c.1 += 1;
}
pub fn update<T: Clone>(s: State<T>, f: Rc<dyn Fn(T) -> T>) {
    let v = f(get(s.clone()));
    set(s, v);
}
/// `State.map`: a new cell holding `f` of the current value (version restarts, as `state()` does).
pub fn state_map<T: Clone, U>(s: State<T>, f: Rc<dyn Fn(T) -> U>) -> State<U> {
    state(f(get(s)))
}

pub fn version<T>(s: State<T>) -> i32 {
    s.0.borrow().1
}

// ---- integers ---------------------------------------------------------------------------------

// Integer overflow is a runtime error, never `NA` (rfcs/0032-compilation-targets.md §2).
pub fn add_i(a: i32, b: i32) -> i32 {
    a.checked_add(b).unwrap_or_else(|| panic!("integer overflow"))
}
pub fn sub_i(a: i32, b: i32) -> i32 {
    a.checked_sub(b).unwrap_or_else(|| panic!("integer overflow"))
}
pub fn mul_i(a: i32, b: i32) -> i32 {
    a.checked_mul(b).unwrap_or_else(|| panic!("integer overflow"))
}

/// An uncaught error stops the program with a message, as `stop()` does on `r`.
pub fn init() {
    std::panic::set_hook(Box::new(|info| {
        let payload = info.payload();
        let msg = if let Some(s) = payload.downcast_ref::<&str>() {
            s.to_string()
        } else if let Some(s) = payload.downcast_ref::<String>() {
            s.clone()
        } else {
            "error".to_string()
        };
        eprintln!("Error: {}", msg);
    }));
}

// ---- Any --------------------------------------------------------------------------------------

/// A value whose type is only known at run time: what `Any` becomes when one binding holds
/// values of several types (RFC §2, *`Any`*). The only things it can do are be passed around,
/// be printed and be narrowed with `as!`.
#[derive(Clone)]
pub struct Dyn {
    value: Rc<dyn std::any::Any>,
    shown: Rc<String>,
}

impl Dyn {
    pub fn new<T: Show + 'static>(x: T) -> Dyn {
        let shown = Rc::new(x.show());
        Dyn { value: Rc::new(x), shown }
    }
    /// `d as! T`: the value back at its type, or a validation error.
    pub fn downcast<T: Clone + 'static>(&self, name: &str) -> T {
        match self.value.downcast_ref::<T>() {
            Some(v) => v.clone(),
            None => panic!("Validation failed for type {}: expected {}", name, name),
        }
    }
}
impl std::fmt::Debug for Dyn {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.shown)
    }
}
impl PartialEq for Dyn {
    fn eq(&self, other: &Self) -> bool {
        self.shown == other.shown
    }
}
impl Show for Dyn {
    fn show(&self) -> String {
        (*self.shown).clone()
    }
}
impl Elem for Dyn {
    fn cell(&self) -> String {
        (*self.shown).clone()
    }
}
