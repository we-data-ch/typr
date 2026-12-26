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
contains <- function(x, ...) UseMethod('contains', x)
cvec <- function(x, ...) UseMethod('cvec', x)
derive <- function(x, ...) UseMethod('derive', x)
dir__create <- function(x, ...) UseMethod('dir__create', x)
div <- function(x, ...) UseMethod('div', x)
div <- function(x, ...) UseMethod('div', x)
dot <- function(x, ...) UseMethod('dot', x)
endsWith <- function(x, ...) UseMethod('endsWith', x)
exec <- function(x, ...) UseMethod('exec', x)
expect <- function(x, ...) UseMethod('expect', x)
expect_equal <- function(x, ...) UseMethod('expect_equal', x)
extend <- function(x, ...) UseMethod('extend', x)
factor <- function(x, ...) UseMethod('factor', x)
file__copy <- function(x, ...) UseMethod('file__copy', x)
file__create <- function(x, ...) UseMethod('file__create', x)
file__exists <- function(x, ...) UseMethod('file__exists', x)
file__remove <- function(x, ...) UseMethod('file__remove', x)
file__rename <- function(x, ...) UseMethod('file__rename', x)
filter <- function(x, ...) UseMethod('filter', x)
fold <- function(x, ...) UseMethod('fold', x)
get <- function(x, ...) UseMethod('get', x)
getOption <- function(x, ...) UseMethod('getOption', x)
head <- function(x, ...) UseMethod('head', x)
is_none <- function(x, ...) UseMethod('is_none', x)
is_some <- function(x, ...) UseMethod('is_some', x)
join <- function(x, ...) UseMethod('join', x)
levels <- function(x, ...) UseMethod('levels', x)
lvec <- function(x, ...) UseMethod('lvec', x)
map <- function(x, ...) UseMethod('map', x)
map <- function(x, ...) UseMethod('map', x)
merge <- function(x, ...) UseMethod('merge', x)
minus <- function(x, ...) UseMethod('minus', x)
minus <- function(x, ...) UseMethod('minus', x)
move <- function(x, ...) UseMethod('move', x)
move <- function(x, ...) UseMethod('move', x)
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
