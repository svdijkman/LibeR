# Prove that the native program header compiles and runs without R/Rcpp headers.
local({
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (.Platform$OS.type == "windows") {
  roots <- unique(c(Sys.getenv("RTOOLS45_HOME"), Sys.getenv("RTOOLS_HOME"), "C:/rtools45"))
  roots <- roots[nzchar(roots)]
  candidates <- file.path(roots, "x86_64-w64-mingw32.static.posix", "bin", "g++.exe")
  compiler <- candidates[file.exists(candidates)][1L]
  if (is.na(compiler)) stop("Rtools45 g++ is required for the native boundary check.")
  # The compiler also invokes its assembler/linker: set the complete toolchain
  # ahead of unrelated MinGW installations, rather than changing only g++.
  Sys.setenv(PATH = paste(dirname(compiler), file.path(dirname(dirname(dirname(compiler))), "usr", "bin"), Sys.getenv("PATH"), sep = ";"))
} else {
  candidates <- Sys.which(c("c++", "g++", "clang++"))
  compiler <- unname(candidates[nzchar(candidates)])[1L]
  if (is.na(compiler)) stop("A C++17 compiler is required for the native boundary check.")
}
executable <- tempfile("liber-native-program-", fileext = if (.Platform$OS.type == "windows") ".exe" else "")
on.exit(unlink(executable, force = TRUE), add = TRUE)
status <- system2(compiler, c(
  "-std=c++17", "-O2", "-I", shQuote(file.path(root, "LibeRtAD", "inst", "include")),
  shQuote(file.path(root, "LibeRtAD", "tests", "native", "program-boundary.cpp")),
  "-o", shQuote(executable)
))
if (!identical(status, 0L)) stop("Native program compilation failed.")
status <- system2(executable)
if (!identical(status, 0L)) stop("Native program execution failed.")
message("Standalone native program boundary passed (no R/Rcpp include or link flags).")
numerical <- tempfile("liber-native-numerical-", fileext = if (.Platform$OS.type == "windows") ".exe" else "")
on.exit(unlink(numerical, force = TRUE), add = TRUE)
status <- system2(compiler, c(
  "-std=c++17", "-O2", "-I", shQuote(file.path(root, "LibeRtAD", "inst", "include")),
  "-I", shQuote(file.path(root, "LibeRation", "src")),
  shQuote(file.path(root, "LibeRation", "tests", "native", "numerical-boundaries.cpp")),
  shQuote(file.path(root, "LibeRation", "src", "native_optimizer_core.cpp")),
  "-o", shQuote(numerical)
))
if (!identical(status, 0L)) stop("Native numerical-contract compilation failed.")
status <- system2(numerical)
if (!identical(status, 0L)) stop("Native numerical-contract execution failed.")
message("Standalone native model/data/tape/ETA/weighted-support/nonparametric/optimizer contracts passed.")
})
