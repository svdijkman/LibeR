# Exercise the actual package Makevars with tiny C++ units. A timestamp check
# also catches unnecessary rebuilds that would produce byte-identical objects.
local({
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  source(file.path(root, "tools", "validation-runtime.R"), local = TRUE)
  liber_validation_configure_rtools(root)
  windows <- .Platform$OS.type == "windows"
  r <- file.path(R.home("bin"), if (windows) "Rcmd.exe" else "R")
  makevars <- if (windows) "Makevars.win" else "Makevars"
  run <- function(command, args) {
    output <- suppressWarnings(system2(command, args, stdout = TRUE, stderr = TRUE))
    if (!is.null(attr(output, "status"))) stop(paste(output, collapse = "\n"))
    if (any(grepl("^making .*\\.d from .*\\.cpp", output))) {
      stop("R's implicit dependency scan ran separately from compilation.")
    }
  }
  check <- function(package) {
    directory <- tempfile("native-build-")
    dir.create(file.path(directory, "src"), recursive = TRUE)
    dir.create(file.path(directory, "inst", "include"), recursive = TRUE)
    previous <- setwd(file.path(directory, "src"))
    on.exit({
      setwd(previous)
      unlink(directory, recursive = TRUE)
    })
    stopifnot(file.copy(file.path(root, package, "src", makevars), makevars))
    nested <- if (package == "LibeRtAD") "../inst/include/value.hpp" else "value.hpp"
    writeLines("#define VALUE 1", nested)
    writeLines(if (package == "LibeRtAD") "#include <value.hpp>" else '#include "value.hpp"',
               "contract.hpp")
    writeLines(c('#include "contract.hpp"', 'extern "C" int engine() { return VALUE; }'),
               "engine.cpp")
    writeLines('extern "C" int other() { return 3; }', "other.cpp")
    sources <- c("engine.cpp", "other.cpp")
    objects <- c("engine.o", "other.o")
    deps <- c("engine.d", "other.d")
    dll <- paste0("probe", .Platform$dynlib.ext)
    build <- function(...) run(r, c(if (!windows) "CMD", "SHLIB", ..., "-o", dll, sources))
    build("--preclean")
    stopifnot(all(file.exists(c(objects, dll))), setequal(Sys.glob("*.d"), deps))
    # Keep intentional changes distinct even on coarse-resolution filesystems.
    Sys.setFileTime(c(sources, nested, "contract.hpp", makevars), Sys.time() - 60)
    Sys.setFileTime(objects, Sys.time() - 30)
    before <- file.mtime(objects)
    build()
    stopifnot(identical(before, file.mtime(objects)))
    writeLines("#define VALUE 2", nested)
    build()
    stopifnot(file.mtime("engine.o") > before[1L], file.mtime("other.o") == before[2L])
    stamp <- file.mtime("engine.o")
    writeLines('extern "C" int other() { return 4; }', "other.cpp")
    build()
    stopifnot(file.mtime("engine.o") == stamp, file.mtime("other.o") > before[2L])
    # Removed headers must not leave a prerequisite that prevents compilation.
    stopifnot(file.remove(nested))
    writeLines("#define VALUE 5", "contract.hpp")
    build("--clean")
    stopifnot(file.exists(dll), !any(file.exists(c(objects, deps))))
    build()
    run(Sys.getenv("MAKE", "make"), c("-f", makevars, "clean"))
    stopifnot(!any(file.exists(c(objects, deps, dll))))
    ignored <- readLines(file.path(root, package, ".Rbuildignore"))
    stopifnot(any(vapply(ignored, grepl, logical(1L), x = "src/engine.d")))
    message(package, " native build passed clean, no-op, transitive and unrelated edits.")
  }
  for (package in c("LibeRtAD", "LibeRation")) check(package)
})
