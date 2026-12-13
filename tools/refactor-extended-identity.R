# Finite, sequential capture/compare driver. Each case has its own process so a
# native crash is recorded, never converted into an acceptable numerical error.
args <- commandArgs(trailingOnly = TRUE)
keys <- c("action", "root", "library", "revision", "output", "baseline",
          "candidate", "check", "cases", "timeout", "report", "approvals")
parsed <- list()
for (arg in args) {
  if (!grepl("^--[^=]+=", arg)) stop("Arguments must use --name=value.", call. = FALSE)
  name <- sub("^--([^=]+)=.*$", "\\1", arg)
  if (!name %in% keys || name %in% names(parsed)) stop("Unknown/duplicate option: ", name, call. = FALSE)
  parsed[[name]] <- sub("^--[^=]+=", "", arg)
}
option <- function(name, default = NULL) if (name %in% names(parsed)) parsed[[name]] else default
required <- function(name) {
  value <- option(name)
  if (is.null(value) || !nzchar(value)) stop("Supply --", name, "=...", call. = FALSE)
  value
}
root <- normalizePath(option("root", "."), winslash = "/", mustWork = TRUE)
source(file.path(root, "tools", "refactor-extended-validation.R"))
source(file.path(root, "tools", "refactor-extended-cases.R"))
case_functions <- .liber_extended_cases(root)
manifest <- .liber_extended_manifest(root, names(case_functions))
action <- match.arg(option("action", "compare"), c("capture", "compare", "manifest"))
if (!is.null(option("approvals")) && action != "compare") {
  stop("Defect-transition approvals apply only to comparison; captures never approve or waive failures.", call. = FALSE)
}

save_capture <- .liber_extended_save_capture

if (action == "manifest") {
  cat("Extended matrix:", length(manifest$cases), "cases\n")
  cat(paste(manifest$cases, collapse = "\n"), "\n")
  quit(save = "no", status = 0L)
}

if (action == "compare") {
  check <- match.arg(option("check", "preservation"), c("preservation", "qualification"))
  report <- if (!is.null(option("report"))) required("report")
  if (!is.null(report) && (file.exists(report) || file.exists(paste0(report, ".previous")))) {
    stop("Supply a new comparison report path. Existing evidence must be retained.", call. = FALSE)
  }
  .liber_extended_assert_evidence_path(required("baseline"))
  .liber_extended_assert_evidence_path(required("candidate"))
  approvals <- approval_path <- approval_hash <- NULL
  if (!is.null(option("approvals"))) {
    approval_path <- normalizePath(required("approvals"), winslash = "/", mustWork = TRUE)
    approval_hash <- .liber_extended_file_hash(approval_path)
    approvals <- jsonlite::fromJSON(approval_path, simplifyVector = FALSE)
    if (is.null(approvals)) stop("A null document cannot record an approval.", call. = FALSE)
  }
  result <- .liber_extended_compare(readRDS(required("baseline")),
                                    readRDS(required("candidate")), manifest, approvals, root)
  if (!is.null(approval_path)) {
    if (!identical(approval_hash, .liber_extended_file_hash(approval_path))) {
      stop("Approval document changed during comparison.", call. = FALSE)
    }
    for (path in names(result$transition_approval$evidence_files)) {
      if (!identical(.liber_extended_file_hash(path), result$transition_approval$evidence_files[[path]])) {
        stop("Approval evidence changed during comparison: ", path, call. = FALSE)
      }
    }
    result$approval_source <- list(path = approval_path, sha256 = approval_hash)
  }
  cat("Full 189-case matrix:", result$full_matrix, "\n")
  cat("Input integrity:", if (result$input_integrity_pass) "PASS" else "FAIL", "\n")
  cat("Preservation:", if (result$preservation_pass) "PASS" else "FAIL", "\n")
  cat("Comparison with explicit defect transitions:", if (result$comparison_pass) "PASS" else "FAIL", "\n")
  cat("Qualification:", if (result$qualification_pass) "PASS" else "BLOCKED", "\n")
  cat("Qualification basis:", result$qualification_basis, "\n")
  if (!is.null(result$transition_approval)) {
    cat("Explicit approval:", result$transition_approval$approval_id,
        "by", result$transition_approval$approved_by, "\n")
    print(result$cases[result$cases$approved_transition, , drop = FALSE], row.names = FALSE)
  }
  print(with(result$cases, table(candidate, preserved, useNA = "ifany")))
  interesting <- result$cases[!result$cases$qualified, , drop = FALSE]
  if (nrow(interesting)) print(interesting, row.names = FALSE)
  cat("Compared numeric leaves:", sum(result$cases$numeric_leaves), "\n")
  cat("Preservation is not convergence, external validation, or clinical qualification.\n")
  if (!is.null(report)) save_capture(result, report)
  code <- if (check == "preservation") {
    if (result$preservation_pass) 0L else 1L
  } else if (!result$comparison_pass) 1L else if (!result$qualification_pass) 2L else 0L
  quit(save = "no", status = code)
}

if (!requireNamespace("callr", quietly = TRUE)) stop("The extended capture requires the installed callr package.", call. = FALSE)
library <- normalizePath(required("library"), winslash = "/", mustWork = TRUE)
out <- required("output")
if (grepl("\\.previous$", out)) stop("The .previous suffix is reserved for recovery checkpoints.", call. = FALSE)
.liber_extended_assert_evidence_path(out)
timeout <- suppressWarnings(as.numeric(option("timeout", "300")))
if (length(timeout) != 1L || !is.finite(timeout) || timeout < 1 || timeout > 3600) {
  stop("--timeout must be 1..3600 seconds per case.", call. = FALSE)
}
selected <- manifest$cases
if (!is.null(option("cases"))) {
  prefixes <- strsplit(option("cases"), ",", fixed = TRUE)[[1L]]
  if (!length(prefixes) || any(!nzchar(prefixes)) || any(!vapply(prefixes, function(prefix) any(startsWith(selected, prefix)), logical(1)))) {
    stop("Every --cases prefix must match at least one case.", call. = FALSE)
  }
  selected <- selected[vapply(selected, function(name) any(startsWith(name, prefixes)), logical(1))]
}
provenance <- .liber_extended_provenance(library, required("revision"))
capture <- list(schema = .liber_extended_schema, manifest = manifest,
                provenance = provenance, selected = selected, records = list(),
                events = list(), active_case = NULL, integrity_failures = list())
if (!file.exists(out) && file.exists(paste0(out, ".previous"))) {
  warning("Primary capture absent; recovering the verified previous checkpoint.", call. = FALSE)
  existing <- readRDS(paste0(out, ".previous"))
} else existing <- if (file.exists(out)) readRDS(out) else NULL
if (!is.null(existing)) {
  .liber_extended_validate(existing, manifest, complete = FALSE)
  .liber_extended_assert_resumable(existing)
  if (!identical(existing$provenance, provenance) || !identical(existing$selected, selected)) {
    stop("Cannot resume a capture from a different build, environment, or selected manifest. Use a new output file.", call. = FALSE)
  }
  capture <- existing
}
guard_inputs <- function(stage) {
  tryCatch(.liber_extended_assert_inputs(root, library, manifest, provenance), error = function(e) {
    capture <<- .liber_extended_poison(capture, stage, e)
    save_capture(capture, out)
    stop(e)
  })
}
guard_inputs("capture-start")
event <- function(name, status) {
  capture$events[[length(capture$events) + 1L]] <<- list(case = name, event = status,
                                                       at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"))
}
if (!is.null(capture$active_case)) {
  name <- capture$active_case
  capture$records[[name]] <- .liber_extended_record(name, "process_failure",
    error = list(class = "interrupted_capture", message = "Previous capture ended with this case unfinished; it is not automatically retried."))
  event(name, "process_failure")
  capture["active_case"] <- list(NULL)
  save_capture(capture, out)
  stop("Recovered an interrupted case. Check for surviving processes before resuming; failure evidence is retained.", call. = FALSE)
}
log_dir <- paste0(out, ".logs")
dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
for (name in selected) {
  if (!is.null(capture$records[[name]])) next
  guard_inputs(paste0("before-worker:", name))
  capture$active_case <- name
  event(name, "started")
  save_capture(capture, out)
  message("START ", match(name, selected), "/", length(selected), " ", name)
  logfile <- file.path(log_dir, sprintf("%03d", match(name, manifest$cases)))
  record <- tryCatch(callr::r(function(root, library, name, seed, manifest, provenance, pid_file) {
    writeLines(as.character(Sys.getpid()), pid_file)
    .libPaths(unique(c(library, .libPaths())))
    Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    source(file.path(root, "tools", "refactor-extended-validation.R"))
    input_error <- tryCatch({ .liber_extended_assert_inputs(root, library, manifest, provenance); NULL }, error = identity)
    if (!is.null(input_error)) return(.liber_extended_record(name, "process_failure",
      error = list(class = class(input_error), message = conditionMessage(input_error)),
      process = .liber_extended_process_info(input_error, pid_file)))
    source(file.path(root, "tools", "refactor-validation.R"))
    source(file.path(root, "tools", "refactor-extended-cases.R"))
    for (package in c("LibeRtAD", "LibeRation")) {
      suppressPackageStartupMessages(loadNamespace(package, lib.loc = library))
      .liber_refactor_assert_library(package, library)
    }
    set.seed(seed)
    cases <- .liber_extended_cases(root)
    warnings <- list()
    tryCatch(withCallingHandlers({
      value <- cases[[name]]()
      issues <- character()
      if (inherits(value, "nm_fit")) {
        for (field in c("objective", "theta", "omega", "sigma")) {
          if (!is.numeric(value[[field]]) || any(!is.finite(value[[field]])) ||
              (field == "objective" && length(value[[field]]) != 1L)) issues <- c(issues, paste("Non-finite/missing fit field:", field))
        }
        if (startsWith(name, "covariance") && !inherits(value$covariance, "nm_covariance")) {
          issues <- c(issues, "Requested covariance did not return nm_covariance.")
        }
      }
      .liber_extended_record(name, "ok", value = .liber_extended_encode(value), warnings = warnings, issues = issues)
    }, warning = function(w) {
      warnings[[length(warnings) + 1L]] <<- list(class = class(w), message = conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) .liber_extended_record(name, "error",
        error = list(class = class(e), message = conditionMessage(e)), warnings = warnings))
  }, args = list(root = root, library = library, name = name, seed = manifest$seed,
                 manifest = manifest, provenance = provenance, pid_file = paste0(logfile, ".pid")),
  libpath = unique(c(library, .libPaths())), timeout = timeout, supervise = TRUE,
  user_profile = FALSE, system_profile = FALSE, stdout = paste0(logfile, ".out"),
  stderr = paste0(logfile, ".err")), error = function(e) {
    .liber_extended_record(name, "process_failure",
      error = list(class = class(e), message = conditionMessage(e)),
      process = .liber_extended_process_info(e, paste0(logfile, ".pid")))
  })
  capture$records[[name]] <- record
  event(name, record$status)
  capture["active_case"] <- list(NULL)
  save_capture(capture, out)
  message("DONE ", name, ": ", .liber_extended_case_policy(name, record, manifest))
  if (record$status == "process_failure" && "liber_refactor_input_change" %in% record$error$class) {
    e <- structure(list(message = record$error$message, call = NULL), class = record$error$class)
    capture <- .liber_extended_poison(capture, paste0("worker-start:", name), e)
    save_capture(capture, out)
    stop(e)
  }
  guard_inputs(paste0("after-worker:", name))
}
guard_inputs("capture-complete")
.liber_extended_validate(capture, manifest)
policies <- vapply(selected, function(name) .liber_extended_case_policy(name, capture$records[[name]], manifest), character(1))
print(table(policies))
cat("Capture complete:", length(selected), "cases. Compare explicitly; this is not a qualification pass.\n")
quit(save = "no", status = if (any(policies %in% c("process-failure", "unexpected-error", "missing-expected-rejection"))) 1L else 0L)
