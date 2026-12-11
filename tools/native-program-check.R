# Compile every manifest-listed R-independent contract without R/Rcpp headers.
# Compiler-generated dependency files verify coverage; token scans alone do not.
local({
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(root, "tools", "native-contracts.R"), local = TRUE)
manifest <- liber_native_contracts(root)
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
artifacts <- character()
on.exit(unlink(artifacts, force = TRUE), add = TRUE)
all_compiled <- character()
for (name in names(manifest$standalone)) {
  unit <- manifest$standalone[[name]]
  executable <- tempfile(paste0("liber-native-", name, "-"),
    fileext = if (.Platform$OS.type == "windows") ".exe" else "")
  artifacts <- c(artifacts, executable)
  include_flags <- as.vector(rbind("-I", shQuote(file.path(root, unit$include_directories))))
  objects <- dependencies <- character()
  for (source in unit$sources) {
    object <- tempfile("liber-native-object-", fileext = ".o")
    depfile <- tempfile("liber-native-deps-", fileext = ".d")
    artifacts <- c(artifacts, object, depfile)
    status <- system2(compiler, c(
      "-std=c++17", "-O2", "-pthread", include_flags,
      "-MMD", "-MF", shQuote(depfile), "-MT", "liber_native",
      "-c", shQuote(file.path(root, source)), "-o", shQuote(object)
    ))
    if (!identical(status, 0L)) stop("Native contract compilation failed: ", source)
    objects <- c(objects, object)
    dependencies <- c(dependencies, liber_native_dependency_paths(depfile))
  }
  expected <- normalizePath(file.path(root, c(unname(unit$headers), unit$sources)),
                            winslash = "/", mustWork = TRUE)
  missing <- setdiff(expected, dependencies)
  if (length(missing)) {
    stop("Standalone compiler did not include manifest contract(s): ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  status <- system2(compiler, c("-pthread", shQuote(objects), "-o", shQuote(executable)))
  if (!identical(status, 0L)) stop("Native contract link failed: ", name)
  status <- system2(executable)
  if (!identical(status, 0L)) stop("Native contract execution failed: ", name)
  all_compiled <- union(all_compiled, expected)
  message("Standalone ", name, " contract passed: compiler-confirmed coverage of ",
          length(unit$headers), " headers; no R/Rcpp include or link flags.")
}
expected <- normalizePath(file.path(root, liber_validate_native_contracts(manifest, root)),
                          winslash = "/", mustWork = TRUE)
if (length(setdiff(expected, all_compiled))) stop("Native contract manifest coverage drifted.")
message("Every R-independent contract has standalone compile/runtime coverage (",
        length(expected), " files). The ", length(manifest$r_coupled_members),
        " R-coupled member kernels are intentionally not in that category.")
})
