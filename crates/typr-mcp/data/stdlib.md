# TypR Standard Library

> Auto-generated from `configs/std/*.ty` by `typr std doc --format md`.
> Compiled signatures (T1) are verified by the type-checker.

**33** documented entities (0 with structured metadata).

## `_typR` package  
- **`Option`** `.Some(T) | .None`
- **`unwrap`** `(value: Option<T>) -> T`
- **`expect`** `(value: Option<T>, msg: char) -> T`
- **`unwrap_or`** `(value: Option<T>, alternative: T) -> T`
- **`is_some`** `(value: Option<T>) -> bool`
- **`is_none`** `(value: Option<T>) -> bool`
- **`Plot`** `{ ann: bool, axes: bool, kind: char, log: char, main: char, sub: char, x: [#N, num], xlab: char, xlim: [2, num], y: [#N, num], ylab: char, ylim: [2, num] }`
- **`bplot`** `Plot`
- **`lvec`** `(a: [#M, T]) -> [1, [#M, T]]`
- **`cvec`** `(a: [#M, T]) -> [#M, [1, T]]`
- **`System2`** `{ args: [#N, char], command: char, stderr: char, stdin: char, stdout: char }`
- **`Factor`** `= int`
- **`State`** `= any`
- **`Foreign`** `= any`
- **`Eq`** `= interface{ eq: fn(a: SELF, b: SELF) -> bool }`
- **`Ord`** `= interface{ compare: fn(a: SELF, b: SELF) -> int }`
- **`Additive`** `= interface{ `+`: fn(a: SELF, b: SELF) -> SELF
`-`: fn(a: SELF, b: SELF) -> SELF }`
- **`Multiplicative`** `= interface{ `*`: fn(a: SELF, b: SELF) -> SELF }`
- **`Fractional`** `= interface{ `/`: fn(a: SELF, b: SELF) -> SELF }`
- **`Display`** `= interface{ display: fn(a: SELF) -> char }`
- **`Semigroup`** `= interface{ combine: fn(a: SELF, b: SELF) -> SELF }`
- **`Default`** `= interface{ default_of: fn(a: SELF) -> SELF }`
- **`Parse`** `= interface{ parse_as: fn(a: SELF, b: char) -> Option<SELF> }`
- **`Foldable`** `= interface{ fold_with: fn(a: SELF, b: U, c: fn(a: U, b: T) -> U) -> U }`
- **`Iterator`** `= interface{ has_next: fn(a: SELF) -> bool
current: fn(a: SELF) -> T
advance: fn(a: SELF) -> SELF }`
- **`Tabular`** `= interface{ nrow: fn(a: SELF) -> int
ncol: fn(a: SELF) -> int }`
- **`Monoid`** `{ combine: (T, T) -> T, empty: T }`
- **`ContinuousDistribution`** `= interface{ density: fn(a: SELF, b: num) -> num
cdf: fn(a: SELF, b: num) -> num
quantile: fn(a: SELF, b: num) -> num
sample: fn(a: SELF, b: int) -> [#N, num] }`
- **`DiscreteDistribution`** `= interface{ mass: fn(a: SELF, b: int) -> num
cdf: fn(a: SELF, b: num) -> num
quantile: fn(a: SELF, b: num) -> int
sample: fn(a: SELF, b: int) -> [#N, int] }`
- **`OnlineStatistic`** `= interface{ update_with: fn(a: SELF, b: X) -> SELF
merge_with: fn(a: SELF, b: SELF) -> SELF
finalize: fn(a: SELF) -> R }`
- **`Predictor`** `= interface{ predict: fn(a: SELF, b: X) -> Y }`
- **`Transformer`** `= interface{ fit: fn(a: SELF, b: X) -> SELF
transform: fn(a: SELF, b: X) -> Y }`
- **`Estimator`** `= interface{ fit: fn(a: SELF, b: X, c: Y) -> SELF
predict: fn(a: SELF, b: X) -> Y }`

