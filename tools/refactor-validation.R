# Pure helpers for the numerical refactor gate. Kept separate so corrupt
# baselines and namespace selection can be tested without running estimators.
.liber_refactor_numeric_bytes <- function(value) {
  vapply(as.double(value), function(element) {
    paste(format(writeBin(element, raw(), size = 8L), width = 2L), collapse = "")
  }, character(1))
}

.liber_refactor_validate_baseline <- function(results, methods, modes) {
  same_names <- function(x, expected) {
    is.list(x) && length(x) == length(expected) &&
      !is.null(names(x)) && !anyDuplicated(names(x)) && setequal(names(x), expected)
  }
  fail <- function(detail) stop("Invalid refactor baseline: ", detail, call. = FALSE)
  if (!same_names(results, modes)) fail("numerical modes are missing or unexpected.")
  fields <- c("objective", "theta", "omega", "sigma")
  for (mode in modes) {
    if (!same_names(results[[mode]], methods)) fail(paste(mode, "estimator entries are incomplete."))
    for (method in methods) {
      result <- results[[mode]][[method]]
      label <- paste(mode, method, sep = "/")
      if (!same_names(result, c("values", "bytes")) ||
          !same_names(result$values, fields) || !same_names(result$bytes, fields)) {
        fail(paste(label, "result fields are incomplete."))
      }
      if (length(result$values$objective) != 1L) fail(paste(label, "objective is missing."))
      for (field in fields) {
        value <- result$values[[field]]
        bytes <- result$bytes[[field]]
        if (!is.numeric(value) || any(!is.finite(value)) || !is.character(bytes) ||
            !identical(bytes, .liber_refactor_numeric_bytes(value))) {
          fail(paste(label, field, "numeric values and byte evidence do not agree."))
        }
      }
    }
  }
  invisible(TRUE)
}

.liber_refactor_assert_library <- function(package, library) {
  expected <- normalizePath(file.path(library, package), winslash = "/", mustWork = TRUE)
  actual <- normalizePath(getNamespaceInfo(asNamespace(package), "path"), winslash = "/", mustWork = TRUE)
  if (.Platform$OS.type == "windows") {
    expected <- tolower(expected)
    actual <- tolower(actual)
  }
  if (!identical(actual, expected)) {
    stop("Refactor gate loaded ", package, " from a different library. Restart R and use the requested verification library.", call. = FALSE)
  }
  invisible(TRUE)
}
