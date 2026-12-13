# Explicit release/refactor qualification entry point. Installs nothing and
# runs baseline/candidate captures sequentially; a retry needs a fresh directory.
args <- commandArgs(trailingOnly = TRUE)
allowed <- c("baseline-library", "candidate-library", "baseline-revision",
             "candidate-revision", "evidence", "root", "timeout", "step-timeout", "plan", "approvals")
options <- list()
for (argument in args) {
  if (!grepl("^--[^=]+=", argument)) stop("Use --name=value arguments.", call. = FALSE)
  key <- sub("^--([^=]+)=.*$", "\\1", argument)
  if (!key %in% allowed || key %in% names(options)) stop("Unknown/duplicate argument: ", key, call. = FALSE)
  options[[key]] <- sub("^--[^=]+=", "", argument)
}
get_option <- function(key, default = NULL) if (key %in% names(options)) options[[key]] else default
require_option <- function(key) {
  value <- get_option(key)
  if (is.null(value) || !nzchar(value)) stop("Supply --", key, "=...", call. = FALSE)
  value
}
root <- normalizePath(get_option("root", "."), winslash = "/", mustWork = TRUE)
base_library <- normalizePath(require_option("baseline-library"), winslash = "/", mustWork = TRUE)
candidate_library <- normalizePath(require_option("candidate-library"), winslash = "/", mustWork = TRUE)
path_key <- function(path) if (.Platform$OS.type == "windows") tolower(path) else path
if (identical(path_key(base_library), path_key(candidate_library))) {
  stop("Baseline and candidate must be distinct isolated libraries, not the same build compared with itself.", call. = FALSE)
}
base_revision <- require_option("baseline-revision")
candidate_revision <- require_option("candidate-revision")
# Resolve paths supplied by the operator before changing to the fixture root.
# On Unix normalizePath() can leave a nonexistent relative path unchanged.
evidence <- path.expand(require_option("evidence"))
if (!startsWith(evidence, "/") &&
    !(.Platform$OS.type == "windows" && grepl("^([A-Za-z]:|)[/\\\\]", evidence))) {
  evidence <- file.path(getwd(), evidence)
}
evidence <- normalizePath(evidence, winslash = "/", mustWork = FALSE)
approval_path <- if ("approvals" %in% names(options)) {
  normalizePath(require_option("approvals"), winslash = "/", mustWork = TRUE)
}
timeout <- suppressWarnings(as.numeric(get_option("timeout", "300")))
if (length(timeout) != 1L || !is.finite(timeout) || timeout < 1 || timeout > 3600) {
  stop("--timeout must be 1..3600 seconds per extended case.", call. = FALSE)
}
step_timeout <- suppressWarnings(as.numeric(get_option("step-timeout", "3600")))
if (length(step_timeout) != 1L || !is.finite(step_timeout) || step_timeout < 1 || step_timeout > 21600) {
  stop("--step-timeout must be 1..21600 seconds per complete capture step.", call. = FALSE)
}
plan <- get_option("plan", "false")
if (!plan %in% c("true", "false")) stop("--plan must be true or false.", call. = FALSE)
for (library in c(base_library, candidate_library)) for (package in c("LibeRtAD", "LibeRation")) {
  if (!file.exists(file.path(library, package, "DESCRIPTION"))) {
    stop("Isolated library lacks ", package, ": ", library, call. = FALSE)
  }
}
if (file.exists(evidence) && (!dir.exists(evidence) ||
    length(list.files(evidence, all.files = TRUE, no.. = TRUE)))) {
  stop("Use a fresh evidence directory; qualification never overwrites previous results.", call. = FALSE)
}
setwd(root) # This script runs in its own process; the caller's directory is unchanged.
source(file.path(root, "tools", "refactor-extended-validation.R"))
source(file.path(root, "tools", "refactor-extended-cases.R"))
inputs <- list(
  baseline = .liber_extended_provenance(base_library, base_revision),
  candidate = .liber_extended_provenance(candidate_library, candidate_revision),
  fixture = .liber_extended_manifest(root, names(.liber_extended_cases(root))),
  root = root, timeout = timeout, step_timeout = step_timeout,
  started_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
)
if (!is.null(approval_path)) {
  inputs$approval <- list(path = approval_path, sha256 = .liber_extended_file_hash(approval_path))
  approval <- jsonlite::fromJSON(approval_path, simplifyVector = FALSE)
  # Reject a null document or a different build before spending time on fits.
  # The comparator validates every individual record and its supporting evidence.
  if (!is.list(approval) || !length(approval$transitions) ||
      !identical(approval$manifest_sha256, .liber_extended_hash(inputs$fixture)) ||
      !identical(approval$baseline_build_sha256, .liber_extended_hash(inputs$baseline)) ||
      !identical(approval$candidate_build_sha256, .liber_extended_hash(inputs$candidate))) {
    stop("Approval must name the exact fixture, both builds and individual transitions.", call. = FALSE)
  }
}
verify_inputs <- function() {
  if (!is.null(approval_path) &&
      !identical(inputs$approval$sha256, .liber_extended_file_hash(approval_path))) {
    stop("Approval document changed during qualification.", call. = FALSE)
  }
  if (!identical(inputs$fixture, .liber_extended_manifest(root, inputs$fixture$cases)) ||
      !identical(inputs$baseline, .liber_extended_provenance(base_library, base_revision)) ||
      !identical(inputs$candidate, .liber_extended_provenance(candidate_library, candidate_revision))) {
    stop("Fixture or installed build inputs changed during qualification; the mixed capture is not admissible.", call. = FALSE)
  }
  invisible(TRUE)
}
artifact <- function(name) file.path(evidence, name)
report <- artifact(if (is.null(approval_path)) "extended-comparison.rds" else "extended-reviewed.rds")
verify_review <- function() {
  read_capture <- function(name, provenance) {
    path <- artifact(name)
    .liber_extended_assert_evidence_path(path)
    capture <- readRDS(path)
    if (!identical(capture$provenance, provenance)) stop("Capture build differs from qualification inputs.")
    capture
  }
  replay <- .liber_extended_compare(
    read_capture("extended-base.rds", inputs$baseline),
    read_capture("extended-candidate.rds", inputs$candidate), inputs$fixture, approval, root)
  saved <- readRDS(report)
  if (!identical(saved$approval_source, inputs$approval) ||
      !identical(saved[names(replay)], replay) || !isTRUE(replay$qualification_pass) ||
      !identical(replay$qualification_basis, "reviewed-defect-transitions")) {
    stop("Reviewed qualification report does not reproduce.", call. = FALSE)
  }
  cat("Strict preservation:", if (replay$preservation_pass) "PASS" else "FAIL", "\n")
  cat("Reviewed defect corrections:", length(replay$transition_approval$cases),
      "under", replay$transition_approval$approval_id, "\n")
}
steps <- list(
  original_verifier = c("tools/refactor-gate-check.R"),
  extended_verifier = c("tools/refactor-extended-gate-check.R"),
  original_capture = c("tools/refactor-bit-identity.R", "--action=capture",
    paste0("--library=", base_library), paste0("--baseline=", artifact("official-baseline.rds")), paste0("--root=", root)),
  original_compare = c("tools/refactor-bit-identity.R", "--action=compare",
    paste0("--library=", candidate_library), paste0("--baseline=", artifact("official-baseline.rds")), paste0("--root=", root)),
  extended_baseline = c("tools/refactor-extended-identity.R", "--action=capture",
    paste0("--library=", base_library), paste0("--revision=", base_revision),
    paste0("--output=", artifact("extended-base.rds")), paste0("--root=", root), paste0("--timeout=", timeout)),
  extended_candidate = c("tools/refactor-extended-identity.R", "--action=capture",
    paste0("--library=", candidate_library), paste0("--revision=", candidate_revision),
    paste0("--output=", artifact("extended-candidate.rds")), paste0("--root=", root), paste0("--timeout=", timeout)),
  extended_qualification = c("tools/refactor-extended-identity.R", "--action=compare",
    paste0("--baseline=", artifact("extended-base.rds")), paste0("--candidate=", artifact("extended-candidate.rds")),
    "--check=qualification", paste0("--report=", report), paste0("--root=", root),
    if (!is.null(approval_path)) paste0("--approvals=", approval_path))
)
if (plan == "true") {
  for (name in names(steps)) cat(name, ": ", paste(shQuote(steps[[name]]), collapse = " "), "\n", sep = "")
  quit(save = "no", status = 0L)
}
dir.create(evidence, recursive = TRUE, showWarnings = FALSE)
saveRDS(inputs, artifact("build-inputs.rds"), version = 3L)
results <- list()
for (name in names(steps)) {
  message("Qualification step: ", name, " (log: ", artifact(paste0(name, ".log")), ")")
  # Bound the old in-process 22-fit gate too, not just the newer per-case driver.
  limit <- min(step_timeout, if (grepl("verifier$", name)) 60 else
    if (grepl("^original_", name)) 300 else if (name == "extended_qualification") 120 else step_timeout)
  input_failure <- NULL
  status <- tryCatch({
    verify_inputs()
    status <- suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(steps[[name]])),
      stdout = artifact(paste0(name, ".log")), stderr = artifact(paste0(name, ".log")),
      timeout = limit
    ))
    if (name == "extended_qualification" && status == 0L && !is.null(approval_path)) {
      verify_review()
    }
    verify_inputs()
    status
  }, error = function(error) {
    input_failure <<- conditionMessage(error)
    message("Unable to execute ", name, ": ", conditionMessage(error))
    1L
  })
  results[[name]] <- list(arguments = steps[[name]], exit_status = as.integer(status),
    timeout_seconds = limit, error = input_failure,
    completed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"))
  saveRDS(results, artifact("steps.rds"), version = 3L)
  if (!is.null(input_failure) || status == 124L ||
      (name %in% c("original_verifier", "extended_verifier") && status != 0L)) break
}
statuses <- vapply(results, `[[`, integer(1), "exit_status")
print(statuses)
passed <- length(results) == length(steps) && all(statuses == 0L)
cat("Release/refactor numerical qualification:", if (passed) "PASS" else "BLOCKED", "\n")
cat("This gate does not replace package/integration checks, external validation or clinical qualification.\n")
code <- if (passed) 0L else if (length(results) == length(steps) &&
  identical(unname(tail(statuses, 1L)), 2L) && all(head(statuses, -1L) == 0L)) 2L else 1L
quit(save = "no", status = code)
