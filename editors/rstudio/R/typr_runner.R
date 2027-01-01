get_executable <- function() {
  if (.Platform$OS.type == "windows") "typr.exe" else "typr"
}

# Folders where the TypR installers and Cargo put the binary. RStudio started
# from a desktop icon often does not inherit the PATH of the user's shell, so
# looking at the PATH alone would miss a valid installation.
install_dirs <- function() {
  if (.Platform$OS.type == "windows") {
    c(
      file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "typr"),
      file.path(Sys.getenv("USERPROFILE"), ".cargo", "bin")
    )
  } else {
    c(
      path.expand(c("~/.local/bin", "~/.cargo/bin")),
      "/usr/local/bin",
      "/opt/homebrew/bin"
    )
  }
}

#' Path of the TypR executable
#'
#' The package does not ship the TypR compiler, it uses the one installed on
#' the system. It is searched in this order:
#' \enumerate{
#'   \item the R option `typr.path`, when set;
#'   \item the `PATH`;
#'   \item the usual installation folders (install script, Cargo, Homebrew).
#' }
#'
#' @return The path of the executable. Fails if TypR is not found.
#' @examples
#' \dontrun{
#' # In ~/.Rprofile, to use a specific executable:
#' options(typr.path = "/path/to/typr")
#' }
#' @md
#' @export
typr_path <- function() {
  configured <- getOption("typr.path")
  if (!is.null(configured)) {
    if (!utils::file_test("-f", configured)) {
      stop("The option `typr.path` points to a missing file: ", configured, call. = FALSE)
    }
    return(normalizePath(configured))
  }

  on_path <- unname(Sys.which("typr"))
  if (nzchar(on_path)) {
    return(on_path)
  }

  candidates <- file.path(install_dirs(), get_executable())
  found <- candidates[utils::file_test("-f", candidates)]
  if (length(found) > 0) {
    return(found[1])
  }

  stop(
    "TypR is not installed, or RStudio cannot find it.\n",
    "  - Install it: https://github.com/we-data-ch/typr#install\n",
    "  - Already installed? Run `", if (.Platform$OS.type == "windows") "where" else "which",
    " typr` in a terminal, then add to your .Rprofile:\n",
    "      options(typr.path = \"/path/to/typr\")",
    call. = FALSE
  )
}

#' Version of the TypR executable
#' @return The version of the executable given by [typr_path()], as a string.
#' @md
#' @export
typr_version <- function() {
  out <- system2(typr_path(), "--version", stdout = TRUE)
  sub("^\\S+\\s+", "", out[1])
}

# Runs typr in `dir`, prints its output, and returns its exit code invisibly.
run_typr <- function(args, dir = getwd()) {
  exe <- typr_path()
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)

  # system2() warns on a non-zero exit code; it is reported below instead.
  out <- suppressWarnings(system2(exe, args, stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (is.null(status)) status <- 0L

  Encoding(out) <- "UTF-8"
  cat(out, sep = "\n")
  if (status != 0L) {
    message("typr ", args[1], " failed (exit code ", status, ")")
  }
  invisible(status)
}

# Path of the file open in the source editor, or NULL (none, or never saved).
active_file <- function() {
  if (!rstudioapi::isAvailable()) return(NULL)
  path <- rstudioapi::getSourceEditorContext()$path
  if (is.null(path) || !nzchar(path)) return(NULL)
  path.expand(path)
}

# Closest folder containing TypR/main.ty, from `dir` upwards, or NULL. The typr
# project commands only work from that folder.
find_root <- function(dir) {
  dir <- normalizePath(dir, winslash = "/", mustWork = FALSE)
  repeat {
    if (file.exists(file.path(dir, "TypR", "main.ty"))) return(dir)
    parent <- dirname(dir)
    if (parent == dir) return(NULL)
    dir <- parent
  }
}

# Root of the project of the open file, else of the working directory.
project_root <- function() {
  file <- active_file()
  root <- if (!is.null(file)) find_root(dirname(file))
  if (is.null(root)) root <- find_root(getwd())
  if (is.null(root)) {
    stop(
      "No TypR project found (no TypR/main.ty above the open file or ", getwd(), ").\n",
      "Create one with typr.runner::new(\"path/to/project\").",
      call. = FALSE
    )
  }
  root
}

#' Create a TypR project
#' @param path Path of the project to create. Its last component is the name of
#'   the project; the parent folder must exist.
#' @return The exit code of `typr`, invisibly.
#' @md
#' @export
new <- function(path) {
  parent <- dirname(path.expand(path))
  if (!dir.exists(parent)) {
    stop("The folder does not exist: ", parent, call. = FALSE)
  }
  run_typr(c("new", shQuote(basename(path))), dir = parent)
}

#' Run the TypR file open in the editor
#' @return The exit code of `typr`, invisibly.
#' @md
#' @export
run_file <- function() {
  file <- active_file()
  if (is.null(file) || !grepl("\\.ty$", file)) {
    stop("Open a saved `.ty` file in the editor first.", call. = FALSE)
  }
  run_typr(c("run", shQuote(basename(file))), dir = dirname(file))
}

#' Run, build, check or test the current TypR project
#'
#' The project is the one of the file open in the editor or, failing that, of
#' the working directory.
#'
#' @return The exit code of `typr`, invisibly.
#' @md
#' @name project
NULL

#' @rdname project
#' @export
run <- function() run_typr("run", dir = project_root())

#' @rdname project
#' @export
build <- function() run_typr("build", dir = project_root())

#' @rdname project
#' @export
check <- function() run_typr("check", dir = project_root())

#' @rdname project
#' @export
test <- function() run_typr("test", dir = project_root())
