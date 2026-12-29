#' @include std.R
#' @export
`%<+>%` <- function(x, ...) UseMethod('%<+>%', x)
#' @export
`%>=>%` <- function(x, ...) UseMethod('%>=>%', x)
#' @export
`%>>%` <- function(x, ...) UseMethod('%>>%', x)
#' @export
add <- function(x, ...) UseMethod('add', x)
#' @export
add <- function(x, ...) UseMethod('add', x)
#' @export
annotate_factor <- function(x, ...) UseMethod('annotate_factor', x)
#' @export
as__character <- function(x, ...) UseMethod('as__character', x)
#' @export
as__character <- function(x, ...) UseMethod('as__character', x)
#' @export
as_vec <- function(x, ...) UseMethod('as_vec', x)
#' @export
bsystem2 <- function(x, ...) UseMethod('bsystem2', x)
#' @export
colMeans <- function(x, ...) UseMethod('colMeans', x)
#' @export
colMeans <- function(x, ...) UseMethod('colMeans', x)
#' @export
colSums <- function(x, ...) UseMethod('colSums', x)
#' @export
colSums <- function(x, ...) UseMethod('colSums', x)
#' @export
colnames <- function(x, ...) UseMethod('colnames', x)
#' @export
contains <- function(x, ...) UseMethod('contains', x)
#' @export
cvec <- function(x, ...) UseMethod('cvec', x)
#' @export
dbl <- function(x, ...) UseMethod('dbl', x)
#' @export
derive <- function(x, ...) UseMethod('derive', x)
#' @export
dir__create <- function(x, ...) UseMethod('dir__create', x)
#' @export
dir__create <- function(x, ...) UseMethod('dir__create', x)
#' @export
div <- function(x, ...) UseMethod('div', x)
#' @export
div <- function(x, ...) UseMethod('div', x)
#' @export
dot <- function(x, ...) UseMethod('dot', x)
#' @export
endsWith <- function(x, ...) UseMethod('endsWith', x)
#' @export
exec <- function(x, ...) UseMethod('exec', x)
#' @export
expect <- function(x, ...) UseMethod('expect', x)
#' @export
expect_equal <- function(x, ...) UseMethod('expect_equal', x)
#' @export
extend <- function(x, ...) UseMethod('extend', x)
#' @export
factor <- function(x, ...) UseMethod('factor', x)
#' @export
file__copy <- function(x, ...) UseMethod('file__copy', x)
#' @export
file__create <- function(x, ...) UseMethod('file__create', x)
#' @export
file__exists <- function(x, ...) UseMethod('file__exists', x)
#' @export
file__remove <- function(x, ...) UseMethod('file__remove', x)
#' @export
file__rename <- function(x, ...) UseMethod('file__rename', x)
#' @export
filter <- function(x, ...) UseMethod('filter', x)
#' @export
fold <- function(x, ...) UseMethod('fold', x)
#' @export
get <- function(x, ...) UseMethod('get', x)
#' @export
getOption <- function(x, ...) UseMethod('getOption', x)
#' @export
h <- function(x, ...) UseMethod('h', x)
#' @export
half <- function(x, ...) UseMethod('half', x)
#' @export
head <- function(x, ...) UseMethod('head', x)
#' @export
inc <- function(x, ...) UseMethod('inc', x)
#' @export
is_none <- function(x, ...) UseMethod('is_none', x)
#' @export
is_some <- function(x, ...) UseMethod('is_some', x)
#' @export
join <- function(x, ...) UseMethod('join', x)
#' @export
k <- function(x, ...) UseMethod('k', x)
#' @export
levels <- function(x, ...) UseMethod('levels', x)
#' @export
lvec <- function(x, ...) UseMethod('lvec', x)
#' @export
map <- function(x, ...) UseMethod('map', x)
#' @export
map <- function(x, ...) UseMethod('map', x)
#' @export
merge <- function(x, ...) UseMethod('merge', x)
#' @export
minus <- function(x, ...) UseMethod('minus', x)
#' @export
minus <- function(x, ...) UseMethod('minus', x)
#' @export
mul <- function(x, ...) UseMethod('mul', x)
#' @export
mul <- function(x, ...) UseMethod('mul', x)
#' @export
ncol <- function(x, ...) UseMethod('ncol', x)
#' @export
ncol <- function(x, ...) UseMethod('ncol', x)
#' @export
nlevels <- function(x, ...) UseMethod('nlevels', x)
#' @export
nrow <- function(x, ...) UseMethod('nrow', x)
#' @export
nrow <- function(x, ...) UseMethod('nrow', x)
#' @export
nzchar <- function(x, ...) UseMethod('nzchar', x)
#' @export
plot <- function(x, ...) UseMethod('plot', x)
#' @export
q <- function(x, ...) UseMethod('q', x)
#' @export
reduce <- function(x, ...) UseMethod('reduce', x)
#' @export
rowMeans <- function(x, ...) UseMethod('rowMeans', x)
#' @export
rowMeans <- function(x, ...) UseMethod('rowMeans', x)
#' @export
rowSums <- function(x, ...) UseMethod('rowSums', x)
#' @export
rowSums <- function(x, ...) UseMethod('rowSums', x)
#' @export
rownames <- function(x, ...) UseMethod('rownames', x)
#' @export
seq <- function(x, ...) UseMethod('seq', x)
#' @export
set <- function(x, ...) UseMethod('set', x)
#' @export
set_at <- function(x, ...) UseMethod('set_at', x)
#' @export
setwd <- function(x, ...) UseMethod('setwd', x)
#' @export
show_it <- function(x, ...) UseMethod('show_it', x)
#' @export
sort <- function(x, ...) UseMethod('sort', x)
#' @export
startsWith <- function(x, ...) UseMethod('startsWith', x)
#' @export
state <- function(x, ...) UseMethod('state', x)
#' @export
sum <- function(x, ...) UseMethod('sum', x)
#' @export
system2 <- function(x, ...) UseMethod('system2', x)
#' @export
t <- function(x, ...) UseMethod('t', x)
#' @export
tail <- function(x, ...) UseMethod('tail', x)
#' @export
to_native <- function(x, ...) UseMethod('to_native', x)
#' @export
to_nullable <- function(x, ...) UseMethod('to_nullable', x)
#' @export
unique <- function(x, ...) UseMethod('unique', x)
#' @export
unlink <- function(x, ...) UseMethod('unlink', x)
#' @export
unwrap <- function(x, ...) UseMethod('unwrap', x)
#' @export
unwrap_or <- function(x, ...) UseMethod('unwrap_or', x)
#' @export
update <- function(x, ...) UseMethod('update', x)
#' @export
version <- function(x, ...) UseMethod('version', x)

# ---- Generated `.default` fallbacks (see r_name_lint.rs) ----
# `colMeans` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'colMeans'").
#' @export
colMeans.default <- function(...) base::colMeans(...)
# `colSums` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'colSums'").
#' @export
colSums.default <- function(...) base::colSums(...)
# `colnames` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'colnames'").
#' @export
colnames.default <- function(...) base::colnames(...)
# `getOption` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'getOption'").
#' @export
getOption.default <- function(...) base::getOption(...)
# `ncol` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'ncol'").
#' @export
ncol.default <- function(...) base::ncol(...)
# `nrow` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'nrow'").
#' @export
nrow.default <- function(...) base::nrow(...)
# `nzchar` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'nzchar'").
#' @export
nzchar.default <- function(...) base::nzchar(...)
# `q` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'q'").
#' @export
q.default <- function(...) base::q(...)
# `rowMeans` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'rowMeans'").
#' @export
rowMeans.default <- function(...) base::rowMeans(...)
# `rowSums` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'rowSums'").
#' @export
rowSums.default <- function(...) base::rowSums(...)
# `rownames` is not S3-generic in `base`: without this, the stub above
# would strand it ("no applicable method for 'rownames'").
#' @export
rownames.default <- function(...) base::rownames(...)
# `head` is S3-generic in `utils`, but its default method is only registered
# there: the stub above cannot reach it, and `utils::head` would come back here.
#' @export
head.default <- function(...) utils::getS3method("head", "default", envir = asNamespace("utils"))(...)
# `tail` is S3-generic in `utils`, but its default method is only registered
# there: the stub above cannot reach it, and `utils::tail` would come back here.
#' @export
tail.default <- function(...) utils::getS3method("tail", "default", envir = asNamespace("utils"))(...)
