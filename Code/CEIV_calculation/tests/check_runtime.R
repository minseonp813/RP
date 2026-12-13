# Run with Rscript tests/check_runtime.R [path/to/collective_indices.R].
# COLLECTIVE_R_LIB and Z3_BINARY may point to an alternative library and executable.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: Rscript tests/check_runtime.R [collective_indices.R]")
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script <- gsub("~+~", " ", sub("^--file=", "", script_arg), fixed = TRUE)
root <- dirname(dirname(normalizePath(script, mustWork = TRUE)))
bundle <- file.path(root, "runtime", "macos-arm64")
arm_mac <- Sys.info()[["sysname"]] == "Darwin" && R.version$arch %in% c("arm64", "aarch64")
r46 <- getRversion() >= "4.6" && getRversion() < "4.7"

library_path <- Sys.getenv("COLLECTIVE_R_LIB")
if (!nzchar(library_path) && arm_mac && r46 &&
    file.exists(file.path(bundle, "R-library", "gmp", "libs", "gmp.so"))) {
  library_path <- file.path(bundle, "R-library")
}
if (nzchar(library_path)) {
  if (!dir.exists(library_path)) stop("Missing R library directory: ", library_path)
  Sys.setenv(COLLECTIVE_R_LIB = normalizePath(library_path))
  .libPaths(c(library_path, .libPaths()))
}
packages <- c("haven", "gmp", "jsonlite")
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Cannot load R package ", pkg)
}
z3 <- Sys.getenv("Z3_BINARY")
if (!nzchar(z3)) {
  z3 <- if (arm_mac && file.exists(file.path(bundle, "bin", "z3"))) {
    file.path(bundle, "bin", "z3")
  } else {
    unname(Sys.which("z3"))
  }
}
if (!nzchar(z3) || file.access(z3, mode = 1L) != 0L) {
  stop("Set Z3_BINARY to an executable Z3 binary or install z3 on PATH.")
}
z3 <- normalizePath(z3, mustWork = TRUE)
solver <- if (length(args) == 1L) args[[1L]] else file.path(root, "programs", "collective_indices.R")
source(normalizePath(solver, mustWork = TRUE))

# Exercise the same parser, exact rational representation and Z3 invocation as the estimator.
stopifnot(Q("2/7") + Q("5/7") == Q("1"))
for (engine in c("6", "2")) {
  Sys.setenv(COLLECTIVE_ARITH_SOLVER = engine)
  sat <- z3_check("(= (* 7 x1) 3)", 1L, z3, seconds = 5L)
  unsat <- z3_check(c("(<= x1 0)", "(> x1 0)"), 1L, z3, seconds = 5L)
  if (!identical(sat$status, "sat") || !isTRUE(sat$value[[1L]] == Q("3/7"))) {
    stop("Z3 engine ", engine, " failed the exact rational witness check")
  }
  if (!identical(unsat$status, "unsat")) stop("Z3 engine ", engine, " failed the UNSAT check")
  cat("Arithmetic engine", engine, "passed SAT, exact 3/7 witness, and UNSAT checks\n")
}
cat(R.version.string, "|", R.version$platform, "\n")
cat(system2(z3, "-version", stdout = TRUE), "\n")
for (pkg in packages) cat(pkg, as.character(packageVersion(pkg)), "\n")
