#' @include std.R
add <- function(x, ...) UseMethod('add', x)
add <- function(x, ...) UseMethod('add', x)
annotate_factor <- function(x, ...) UseMethod('annotate_factor', x)
as__character <- function(x, ...) UseMethod('as__character', x)
as__character <- function(x, ...) UseMethod('as__character', x)
as_vec <- function(x, ...) UseMethod('as_vec', x)
bsystem2 <- function(x, ...) UseMethod('bsystem2', x)
colMeans <- function(x, ...) UseMethod('colMeans', x)
colMeans <- function(x, ...) UseMethod('colMeans', x)
colSums <- function(x, ...) UseMethod('colSums', x)
colSums <- function(x, ...) UseMethod('colSums', x)
colnames <- function(x, ...) UseMethod('colnames', x)
compare <- function(x, ...) UseMethod('compare', x)
contains <- function(x, ...) UseMethod('contains', x)
cor <- function(x, ...) UseMethod('cor', x)
cvec <- function(x, ...) UseMethod('cvec', x)
derive <- function(x, ...) UseMethod('derive', x)
dir__create <- function(x, ...) UseMethod('dir__create', x)
div <- function(x, ...) UseMethod('div', x)
div <- function(x, ...) UseMethod('div', x)
dot <- function(x, ...) UseMethod('dot', x)
endsWith <- function(x, ...) UseMethod('endsWith', x)
eq <- function(x, ...) UseMethod('eq', x)
exec <- function(x, ...) UseMethod('exec', x)
expect <- function(x, ...) UseMethod('expect', x)
expect_equal <- function(x, ...) UseMethod('expect_equal', x)
expect_false <- function(x, ...) UseMethod('expect_false', x)
extend <- function(x, ...) UseMethod('extend', x)
factor <- function(x, ...) UseMethod('factor', x)
file__copy <- function(x, ...) UseMethod('file__copy', x)
file__create <- function(x, ...) UseMethod('file__create', x)
file__exists <- function(x, ...) UseMethod('file__exists', x)
file__remove <- function(x, ...) UseMethod('file__remove', x)
file__rename <- function(x, ...) UseMethod('file__rename', x)
#' @export
#' @rawNamespace S3method(filter,default)
filter <- function(x, ...) UseMethod('filter', x)
#' @export
#' @rawNamespace S3method(filter,default)
filter <- function(x, ...) UseMethod('filter', x)
fold <- function(x, ...) UseMethod('fold', x)
get <- function(x, ...) UseMethod('get', x)
getOption <- function(x, ...) UseMethod('getOption', x)
head <- function(x, ...) UseMethod('head', x)
hidden <- function(x, ...) UseMethod('hidden', x)
is_none <- function(x, ...) UseMethod('is_none', x)
is_some <- function(x, ...) UseMethod('is_some', x)
join <- function(x, ...) UseMethod('join', x)
levels <- function(x, ...) UseMethod('levels', x)
lvec <- function(x, ...) UseMethod('lvec', x)
map <- function(x, ...) UseMethod('map', x)
map <- function(x, ...) UseMethod('map', x)
max <- function(x, ...) UseMethod('max', x)
median <- function(x, ...) UseMethod('median', x)
merge <- function(x, ...) UseMethod('merge', x)
min <- function(x, ...) UseMethod('min', x)
#' @export
mine <- function(x, ...) UseMethod('mine', x)
minus <- function(x, ...) UseMethod('minus', x)
minus <- function(x, ...) UseMethod('minus', x)
mul <- function(x, ...) UseMethod('mul', x)
mul <- function(x, ...) UseMethod('mul', x)
ncol <- function(x, ...) UseMethod('ncol', x)
ncol <- function(x, ...) UseMethod('ncol', x)
nlevels <- function(x, ...) UseMethod('nlevels', x)
nrow <- function(x, ...) UseMethod('nrow', x)
nrow <- function(x, ...) UseMethod('nrow', x)
nzchar <- function(x, ...) UseMethod('nzchar', x)
plot <- function(x, ...) UseMethod('plot', x)
reduce <- function(x, ...) UseMethod('reduce', x)
rowMeans <- function(x, ...) UseMethod('rowMeans', x)
rowMeans <- function(x, ...) UseMethod('rowMeans', x)
rowSums <- function(x, ...) UseMethod('rowSums', x)
rowSums <- function(x, ...) UseMethod('rowSums', x)
rownames <- function(x, ...) UseMethod('rownames', x)
sd <- function(x, ...) UseMethod('sd', x)
seq <- function(x, ...) UseMethod('seq', x)
set <- function(x, ...) UseMethod('set', x)
set_at <- function(x, ...) UseMethod('set_at', x)
setwd <- function(x, ...) UseMethod('setwd', x)
sort <- function(x, ...) UseMethod('sort', x)
startsWith <- function(x, ...) UseMethod('startsWith', x)
state <- function(x, ...) UseMethod('state', x)
sum <- function(x, ...) UseMethod('sum', x)
system2 <- function(x, ...) UseMethod('system2', x)
t <- function(x, ...) UseMethod('t', x)
tail <- function(x, ...) UseMethod('tail', x)
to_native <- function(x, ...) UseMethod('to_native', x)
to_nullable <- function(x, ...) UseMethod('to_nullable', x)
unique <- function(x, ...) UseMethod('unique', x)
unlink <- function(x, ...) UseMethod('unlink', x)
unwrap <- function(x, ...) UseMethod('unwrap', x)
unwrap_or <- function(x, ...) UseMethod('unwrap_or', x)
update <- function(x, ...) UseMethod('update', x)
var <- function(x, ...) UseMethod('var', x)
version <- function(x, ...) UseMethod('version', x)

# ---- Generated `.default` fallbacks (see r_name_lint.rs) ----
# `colMeans` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'colMeans'").
colMeans.default <- function(...) base::colMeans(...)
# `colSums` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'colSums'").
colSums.default <- function(...) base::colSums(...)
# `colnames` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'colnames'").
colnames.default <- function(...) base::colnames(...)
# `cor` is not S3-generic in `stats`: without this, the stub above
# would strand it ("no applicable method for 'cor'").
cor.default <- function(...) stats::cor(...)
# `getOption` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'getOption'").
getOption.default <- function(...) base::getOption(...)
# `ncol` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'ncol'").
ncol.default <- function(...) base::ncol(...)
# `nrow` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'nrow'").
nrow.default <- function(...) base::nrow(...)
# `nzchar` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'nzchar'").
nzchar.default <- function(...) base::nzchar(...)
# `rowMeans` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'rowMeans'").
rowMeans.default <- function(...) base::rowMeans(...)
# `rowSums` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'rowSums'").
rowSums.default <- function(...) base::rowSums(...)
# `rownames` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'rownames'").
rownames.default <- function(...) base::rownames(...)
# `var` is not S3-generic in `stats`: without this, the stub above
# would strand it ("no applicable method for 'var'").
var.default <- function(...) stats::var(...)
