# Auditable classification of native boundaries. A no-R-token scan proves only
# direct-call policy; R independence additionally requires the acceptance units
# below to compile/link/run with no R/Rcpp headers or libraries.
liber_native_contract_manifest <- function() {
  list(
    standalone = list(
      program = list(
        sources = "LibeRtAD/tests/native/program-boundary.cpp",
        include_directories = "LibeRtAD/inst/include",
        headers = c(
          "LibeRtAD/program_native.hpp" = "LibeRtAD/inst/include/LibeRtAD/program_native.hpp",
          "LibeRtAD/tape_native.hpp" = "LibeRtAD/inst/include/LibeRtAD/tape_native.hpp"
        )
      ),
      numerical = list(
        sources = c("LibeRation/tests/native/numerical-boundaries.cpp",
                    "LibeRation/src/native_optimizer_core.cpp"),
        include_directories = c("LibeRtAD/inst/include", "LibeRation/src"),
        headers = c(
          "native_event_column.h", "native_numeric_view.h",
          "native_optimizer_core.h", "pk_engine_support.h",
          "pk_engine_model_engine.h", "pk_engine_tape_state.h",
          "pk_engine_eta_optimizer.h", "pk_engine_population_contract.h",
          "pk_engine_stochastic_support.h", "pk_engine_subject_pool.h",
          "pk_engine_weighted_support.h", "pk_engine_nonparametric.h"
        )
      ),
      stochastic = list(
        sources = "LibeRation/tests/native/stochastic-boundaries.cpp",
        include_directories = c("LibeRtAD/inst/include", "LibeRation/src"),
        headers = c(
          "pk_engine_stochastic_context_native.h",
          "pk_engine_stochastic_transitions.h", "pk_engine_laplace_proposal.h",
          "pk_engine_bayes_coordinator.h", "pk_engine_quadrature_kernel.h"
        )
      )
    ),
    # The production adapter binds the serial recording and RNG ports to R.
    r_adapters = "LibeRation/src/pk_engine_stochastic_eta_context.h"
  )
}

liber_native_contracts <- function(root) {
  manifest <- liber_native_contract_manifest()
  for (name in c("numerical", "stochastic")) {
    headers <- manifest$standalone[[name]]$headers
    manifest$standalone[[name]]$headers <- stats::setNames(
      file.path("LibeRation/src", headers), headers)
  }
  manifest$standalone$stochastic$headers <- c(
    manifest$standalone$stochastic$headers,
    "LibeRtAD/eigen_solver_native.hpp" = "LibeRtAD/inst/include/LibeRtAD/eigen_solver_native.hpp")
  liber_validate_native_contracts(manifest, root)
  manifest
}

liber_validate_native_contracts <- function(manifest, root) {
  expected <- character()
  for (name in names(manifest$standalone)) {
    unit <- manifest$standalone[[name]]
    if (!length(unit$sources) || !length(unit$headers) ||
        is.null(names(unit$headers)) || any(!nzchar(names(unit$headers))) ||
        anyDuplicated(names(unit$headers))) {
      stop("Invalid standalone native manifest entry: ", name, call. = FALSE)
    }
    for (path in c(unit$sources, unname(unit$headers))) {
      if (!file.exists(file.path(root, path))) {
        stop("Native contract source is absent: ", path, call. = FALSE)
      }
    }
    # Headers must be directly included by a declared acceptance source. The
    # compiler-generated dependency files additionally prove that the compiler
    # really included them (rather than a disabled #if branch or a shadow file).
    included <- unlist(lapply(unit$sources, function(path) {
      lines <- readLines(file.path(root, path), warn = FALSE)
      lines <- grep('^\\s*#\\s*include\\s*[<"]', lines, value = TRUE)
      sub('^\\s*#\\s*include\\s*[<"]([^>"]+)[>"].*$', '\\1', lines)
    }), use.names = FALSE)
    missing <- setdiff(names(unit$headers), included)
    if (length(missing)) {
      stop("Native contract is not included by its standalone acceptance unit: ",
           paste(missing, collapse = ", "), call. = FALSE)
    }
    expected <- c(expected, unname(unit$headers), unit$sources[-1L])
  }
  if (length(intersect(expected, manifest$r_adapters))) {
    stop("An R adapter cannot be classified as R-independent.", call. = FALSE)
  }
  invisible(unique(expected))
}

liber_native_dependency_paths <- function(path) {
  # -MT liber_native supplies an unambiguous target even with Windows drive
  # letters and spaces. Makefile escaping is removed after tokenization.
  text <- paste(readLines(path, warn = FALSE), collapse = "\n")
  text <- gsub("\\\\\n", " ", text)
  text <- sub("^liber_native:[[:space:]]*", "", text)
  tokens <- regmatches(text, gregexpr("(?:\\\\.|[^[:space:]])+", text,
                                    perl = TRUE))[[1L]]
  tokens <- gsub("\\\\(.)", "\\1", tokens, perl = TRUE)
  normalizePath(tokens, winslash = "/", mustWork = TRUE)
}
