# Fast verifier tests: no LibeR namespace, compilation, or numerical fit required.
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(root, "tools", "refactor-extended-validation.R"))
source(file.path(root, "tools", "refactor-extended-cases.R"))
cases <- .liber_extended_cases(root)
manifest <- .liber_extended_manifest(root, names(cases))
stopifnot(length(cases) == 189L,
          length(manifest$expected_errors$compatibility) == 5L,
          length(manifest$expected_errors$known_failure) == 6L)
checks <- 0L
check <- function(value) {
  stopifnot(isTRUE(value))
  checks <<- checks + 1L
}
rejected <- function(expression) inherits(tryCatch(force(expression), error = identity), "error")

# Canonical values preserve storage type, signed zero, dimensions, names,
# dimnames, classes, row names, empty values and deeply nested outputs.
encode <- .liber_extended_encode
different <- function(a, b) !identical(encode(a)$tree, encode(b)$tree)
check(different(1L, 1))
check(different(TRUE, 1L))
check(different(0, -0))
check(different(NA_real_, NaN))
check(different(c(1, 2), matrix(c(1, 2), 2L)))
check(different(matrix(1:6, 2L), matrix(1:6, 3L)))
check(different(setNames(1:2, c("A", "B")), setNames(1:2, c("B", "A"))))
check(different(matrix(1, dimnames = list("A", "B")), matrix(1, dimnames = list("C", "B"))))
check(different(structure(1, class = "first"), structure(1, class = "second")))
check(different(data.frame(x = 1:2), data.frame(x = 1:2, row.names = c("a", "b"))))
check(different(list(a = numeric()), list()))
check(different(NULL, list()))
check(different(1 + 2i, 1 + 3i))
deep <- function(x) { for (i in seq_len(12L)) x <- list(level = x); x }
check(different(deep(1), deep(2)))
check(different(list(time = 1, TIME = 2, path = 3, version = 1L), list(time = 2, TIME = 2, path = 3, version = 1L)))
check(different(list(timing = list(context_cache_hit = FALSE)), list(timing = list(context_cache_hit = TRUE))))
check(identical(encode(list(timing = list(total_seconds = 1)))$tree,
                encode(list(timing = list(total_seconds = 200)))$tree))
check(different(list(timing = list(total_seconds = 1)), list(timing = list(total_seconds = c(1, 2)))))
check(different(list(diagnostics = list(phase_timing = list(calls = list(fit = 1L)))),
                list(diagnostics = list(phase_timing = list(calls = list(fit = 2L))))))
check(identical(encode(list(diagnostics = list(phase_timing = list(seconds = list(fit = 1)))))$tree,
                encode(list(diagnostics = list(phase_timing = list(seconds = list(fit = 9)))))$tree))
check(identical(encode(list(context = new.env()))$opaque, "/context [environment]"))
check(identical(.liber_extended_tree_count(encode(deep(c(a = 1, b = 2)))$tree), encode(deep(c(a = 1, b = 2)))$numeric_leaves))

value <- encode(c(1, -0, NA_real_))
record <- function(name, status = "ok", message = "") {
  if (status == "ok") .liber_extended_record(name, status, value) else
    .liber_extended_record(name, status, error = list(class = c("simpleError", "error", "condition"), message = message))
}
records <- setNames(lapply(manifest$cases, record), manifest$cases)
for (group in manifest$expected_errors) for (name in names(group)) records[[name]] <- record(name, "error", unname(group[[name]]))
events <- unlist(lapply(manifest$cases, function(name) list(
  list(case = name, event = "started", at = "fixture"),
  list(case = name, event = records[[name]]$status, at = "fixture"))), recursive = FALSE)
provenance <- list(revision_label = "self-test", packages = setNames(rep(list(
  list(path = "test-library", version = "1", artifacts = c(DESCRIPTION = paste(rep("a", 64L), collapse = "")))), 2L),
  c("LibeRtAD", "LibeRation")), environment = .liber_extended_environment())
baseline <- list(schema = .liber_extended_schema, manifest = manifest, provenance = provenance,
                 selected = manifest$cases, records = records, events = events, active_case = NULL,
                 integrity_failures = list())
check(isTRUE(.liber_extended_validate(baseline, manifest)))
result <- .liber_extended_compare(baseline, baseline, manifest)
check(result$preservation_pass)
check(!result$qualification_pass)
check(sum(result$cases$candidate == "known-failure") == 6L)
check(sum(result$cases$candidate == "expected-rejection") == 5L)
check(sum(result$cases$candidate == "success") == 178L)
mutate_record <- function(x, name, replacement) {
  x$records[[name]] <- replacement
  for (i in seq_along(x$events)) if (x$events[[i]]$case == name && x$events[[i]]$event != "started") x$events[[i]]$event <- replacement$status
  x
}
name <- manifest$cases[[1L]]
rehashed <- function(r) { r$sha256 <- .liber_extended_hash(r[setdiff(names(r), "sha256")]); r }
expect_invalid <- function(x) check(rejected(.liber_extended_validate(x, manifest)))
x <- baseline; x$records[[name]] <- NULL; expect_invalid(x)
x <- baseline; x$records$unexpected <- record("unexpected"); expect_invalid(x)
x <- baseline; names(x$records)[[2L]] <- name; expect_invalid(x)
x <- baseline; x$manifest$cases <- x$manifest$cases[-1L]; expect_invalid(x)
x <- baseline; x$provenance <- NULL; expect_invalid(x)
x <- baseline; x$provenance$packages$LibeRation$artifacts <- character(); expect_invalid(x)
x <- baseline; x$active_case <- name; expect_invalid(x)
x <- baseline; x$records[[name]]$value$tree$data[[1L]] <- as.raw(255); expect_invalid(x)
x <- baseline; x$records[[name]]$value <- list(); x$records[[name]] <- rehashed(x$records[[name]]); expect_invalid(x)
x <- baseline; x$records[[name]]$value$tree <- NULL
x$records[[name]]$value$sha256 <- .liber_extended_hash(NULL)
x$records[[name]] <- rehashed(x$records[[name]]); expect_invalid(x)
x <- baseline; x$records[[name]]$value$numeric_leaves <- 0L; x$records[[name]] <- rehashed(x$records[[name]]); expect_invalid(x)
x <- baseline; x$events <- x$events[-1L]; expect_invalid(x)
x <- baseline; x$events <- c(x$events, x$events[1L]); expect_invalid(x)
x <- baseline; x$provenance$environment$rng <- "different"
check(rejected(.liber_extended_compare(baseline, x, manifest)))
x <- baseline; x$records[[name]] <- .liber_extended_record(name, "ok", encode(c(1, 0, NA_real_)))
check(!.liber_extended_compare(baseline, x, manifest)$preservation_pass)
check(nzchar(.liber_extended_compare(baseline, x, manifest)$cases$detail[[1L]]))
x <- mutate_record(baseline, name, record(name, "error", "unexpected failure"))
check(!.liber_extended_compare(x, x, manifest)$preservation_pass)
x <- mutate_record(baseline, name, record(name, "process_failure", "PROCESS CRASH"))
check(!.liber_extended_compare(x, x, manifest)$preservation_pass)
check(!.liber_extended_compare(x, x, manifest)$qualification_pass)
compat <- names(manifest$expected_errors$compatibility)[[1L]]
x <- mutate_record(baseline, compat, record(compat))
check(!.liber_extended_compare(x, x, manifest)$preservation_pass)
known <- names(manifest$expected_errors$known_failure)[[1L]]
x <- mutate_record(baseline, known, record(known, "error", "different error"))
check(!.liber_extended_compare(x, x, manifest)$preservation_pass)
# A completely passing matrix qualifies; the known failures are not silently
# waived, and a changed error-to-success outcome still fails preservation.
resolved <- baseline
for (known in names(manifest$expected_errors$known_failure)) resolved <- mutate_record(resolved, known, record(known))
check(.liber_extended_compare(resolved, resolved, manifest)$qualification_pass)
check(!.liber_extended_compare(baseline, resolved, manifest)$preservation_pass)
subset <- resolved; subset$selected <- name; subset$records <- subset$records[name]
subset$events <- Filter(function(x) x$case == name, subset$events)
check(.liber_extended_compare(subset, subset, manifest)$preservation_pass)
check(!.liber_extended_compare(subset, subset, manifest)$qualification_pass)
check(rejected(.liber_extended_compare(subset, resolved, manifest)))

# A late input change poisons even a complete, otherwise identical capture.
# It cannot be resumed after restoring files or reclassified as a numeric match.
drift <- simpleError("Synthetic changed fixture")
poisoned <- .liber_extended_poison(resolved, "capture-complete", drift)
check(isTRUE(.liber_extended_validate(poisoned, manifest)))
check(!.liber_extended_compare(poisoned, poisoned, manifest)$input_integrity_pass)
check(!.liber_extended_compare(poisoned, poisoned, manifest)$preservation_pass)
check(!.liber_extended_compare(poisoned, poisoned, manifest)$qualification_pass)
check(rejected(.liber_extended_assert_resumable(poisoned)))
check(isTRUE(.liber_extended_assert_resumable(resolved)))
x <- poisoned; x$integrity_failures[[1L]]$message <- "changed"; expect_invalid(x)
x <- baseline; x$integrity_failures <- NULL; expect_invalid(x)
x <- mutate_record(baseline, name, record(name, "process_failure", "PROCESS CRASH"))
x$records[[name]]$process$pid <- "wrong type"
x$records[[name]] <- rehashed(x$records[[name]]); expect_invalid(x)

# Fingerprint checks operate on disposable synthetic files, never the real
# installed packages. Exercise changed/deleted fixtures and changed/added code.
input_checks <- function() {
  scratch <- tempfile("liber-extended-inputs-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  fixture <- file.path(scratch, "fixture")
  library <- file.path(scratch, "library")
  for (relative in names(manifest$fixture_sources)) {
    target <- file.path(fixture, relative)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    stopifnot(file.copy(file.path(root, relative), target))
  }
  for (package in c("LibeRtAD", "LibeRation")) {
    path <- file.path(library, package)
    dir.create(file.path(path, "R"), recursive = TRUE)
    dir.create(file.path(path, "libs"))
    writeLines(c(paste("Package:", package), "Version: 1.0.0"), file.path(path, "DESCRIPTION"))
    writeLines("synthetic installed artifact", file.path(path, "R", "synthetic.rdb"))
  }
  expected_manifest <- .liber_extended_manifest(fixture, manifest$cases)
  expected_provenance <- .liber_extended_provenance(library, "synthetic")
  verify <- function() .liber_extended_assert_inputs(fixture, library, expected_manifest, expected_provenance)
  input_rejected <- function() inherits(tryCatch(verify(), error = identity), "liber_refactor_input_change")
  check(isTRUE(verify()))
  check("tools/refactor-validation.R" %in% names(expected_manifest$fixture_sources))
  target <- file.path(fixture, "tools", "refactor-validation.R")
  original <- readBin(target, "raw", n = file.info(target)$size)
  writeLines("changed helper", target); check(input_rejected())
  writeBin(original, target); check(isTRUE(verify()))
  unlink(target); check(input_rejected())
  writeBin(original, target); check(isTRUE(verify()))
  artifact <- file.path(library, "LibeRation", "R", "synthetic.rdb")
  writeLines("changed package", artifact); check(input_rejected())
  writeLines("synthetic installed artifact", artifact); check(isTRUE(verify()))
  added <- file.path(library, "LibeRation", "libs", "unexpected.dll")
  writeLines("new artifact", added); check(input_rejected())
  unlink(added); check(isTRUE(verify()))
  unlink(artifact); check(input_rejected())
  writeLines("synthetic installed artifact", artifact); check(isTRUE(verify()))
  expected_provenance$environment$rng <- "wrong environment"; check(input_rejected())
  expected_provenance <- .liber_extended_provenance(library, "synthetic")
  expected_provenance$revision_label <- NULL; check(input_rejected())

  # Complete -> detected drift -> poison -> primary lost -> inputs restored.
  # The clean recovery generation must remain unusable despite valid hashes.
  expected_provenance <- .liber_extended_provenance(library, "synthetic")
  evidence <- file.path(scratch, "capture.rds")
  .liber_extended_save_capture(resolved, evidence)
  writeLines("changed helper again", target)
  error <- tryCatch(verify(), error = identity)
  check(inherits(error, "liber_refactor_input_change"))
  failed <- .liber_extended_poison(resolved, "capture-complete", error)
  .liber_extended_save_capture(failed, evidence)
  check(identical(readRDS(paste0(evidence, ".previous")), resolved))
  unlink(evidence)
  writeBin(original, target)
  check(isTRUE(verify()))
  check(rejected(.liber_extended_assert_evidence_path(evidence)))
  check(rejected(.liber_extended_assert_evidence_path(paste0(evidence, ".previous"))))
  check(file.exists(.liber_extended_integrity_marker(evidence)))

  # Failure during checkpoint rotation also leaves the sidecar in place.
  evidence <- file.path(scratch, "rotation-failure.rds")
  .liber_extended_save_capture(resolved, evidence)
  dir.create(paste0(evidence, ".previous"))
  writeLines("block rotation", file.path(paste0(evidence, ".previous"), "sentinel"))
  check(suppressWarnings(rejected(.liber_extended_save_capture(failed, evidence))))
  check(rejected(.liber_extended_assert_evidence_path(evidence)))
}
input_checks()

# A harmless child exit verifies real callr exit metadata without any LibeR fit
# or DLL load. Native failure/timeout evidence is never an expected error.
process_checks <- function() {
  pid_file <- tempfile("liber-extended-pid-")
  on.exit(unlink(pid_file), add = TRUE)
  e <- tryCatch(callr::r(function(path) {
    writeLines(as.character(Sys.getpid()), path)
    quit(save = "no", status = 7L)
  }, args = list(path = pid_file), timeout = 10, supervise = TRUE,
  user_profile = FALSE, system_profile = FALSE), error = identity)
  check(inherits(e, "callr_status_error"))
  info <- .liber_extended_process_info(e, pid_file)
  check(identical(info$exit_status, 7))
  check(is.finite(info$pid) && info$pid > 0)
  check(!info$timed_out)
  check(is.na(info$signal))
  timeout <- structure(list(status = -1L), class = c("callr_timeout_error", "error", "condition"))
  check(.liber_extended_process_info(timeout)$timed_out)
  check(is.na(.liber_extended_process_info()$exit_status))
}
process_checks()

# Explicit defect approvals never change strict preservation. They bind exact
# records/builds/evidence and cannot waive new failures or changed successes.
approval_checks <- function() {
  scratch <- tempfile("liber-transition-approval-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  patch <- file.path(scratch, "source-change.patch")
  regression <- file.path(scratch, "regression-result.log")
  writeLines("Synthetic source-change evidence for verifier tests only.", patch)
  writeLines("Synthetic regression result for verifier tests only.", regression)
  evidence <- list(
    list(kind = "source-change", path = patch, sha256 = .liber_extended_file_hash(patch)),
    list(kind = "regression-result", path = regression, sha256 = .liber_extended_file_hash(regression)))
  b <- baseline; h <- resolved
  for (package in c("LibeRtAD", "LibeRation")) {
    b$provenance$packages[[package]]$artifacts[["R/synthetic.rdb"]] <- .liber_extended_hash("before code")
  }
  h$provenance <- b$provenance
  h$provenance$revision_label <- "changed-build"
  h$provenance$packages$LibeRation$artifacts[["R/synthetic.rdb"]] <- .liber_extended_hash("after code")
  make_approval <- function(base = b, candidate = h, case_names = names(manifest$expected_errors$known_failure)) {
    list(schema = 1L, approval_id = "SYNTHETIC-ONLY", approved_by = "Verifier fixture",
         approved_at = "2026-12-11T00:00:00Z", rationale = "Exercise the explicit defect-transition contract.",
         manifest_sha256 = .liber_extended_hash(manifest),
         baseline_build_sha256 = .liber_extended_hash(base$provenance),
         candidate_build_sha256 = .liber_extended_hash(candidate$provenance),
         transitions = lapply(case_names, function(name) list(
           case = name, from = .liber_extended_case_policy(name, base$records[[name]], manifest), to = "success",
           baseline_record_sha256 = base$records[[name]]$sha256,
           candidate_record_sha256 = candidate$records[[name]]$sha256,
           issue_id = "SYNTHETIC-DEFECT", rationale = "Synthetic reviewed correction.", evidence = evidence)))
  }
  approval <- make_approval()
  compare <- function(base = b, candidate = h, document = approval) .liber_extended_compare(base, candidate, manifest, document)
  result <- compare()
  check(!result$preservation_pass)
  check(result$comparison_pass)
  check(result$qualification_pass)
  check(identical(result$qualification_basis, "reviewed-defect-transitions"))
  check(sum(result$cases$approved_transition) == 6L)
  check(identical(result$transition_approval$sha256, .liber_extended_hash(approval)))
  check(!.liber_extended_compare(b, h, manifest)$comparison_pass)
  check(!.liber_extended_compare(b, h, manifest)$qualification_pass)
  invalid <- function(document, base = b, candidate = h) check(rejected(compare(base, candidate, document)))
  a <- approval; a$approved_by <- " "; invalid(a)
  a <- approval; a$approved_at <- "unknown"; invalid(a)
  a <- approval; a$approved_at <- "2026-02-30T10:00:00Z"; invalid(a)
  a <- approval; a$schema <- 9L; invalid(a)
  a <- approval; a$allow_all <- TRUE; invalid(a)
  a <- approval; a$transitions <- list(); invalid(a)
  a <- approval; a$transitions <- c(a$transitions, a$transitions[1L]); invalid(a)
  for (field in c("manifest_sha256", "baseline_build_sha256", "candidate_build_sha256")) {
    a <- approval; a[[field]] <- .liber_extended_hash("different"); invalid(a)
  }
  for (field in c("baseline_record_sha256", "candidate_record_sha256")) {
    a <- approval; a$transitions[[1L]][[field]] <- .liber_extended_hash("different"); invalid(a)
  }
  a <- approval; a$transitions[[1L]]$case <- "scenario/*"; invalid(a)
  a <- approval; a$transitions[[1L]]$from <- "unexpected-error"; invalid(a)
  a <- approval; a$transitions[[1L]]$to <- "known-failure"; invalid(a)
  a <- approval; a$transitions[[1L]]$issue_id <- ""; invalid(a)
  a <- approval; a$transitions[[1L]]$evidence <- evidence[1L]; invalid(a)
  a <- approval; a$transitions[[1L]]$evidence[[2L]]$kind <- "source-change"; invalid(a)
  a <- approval; a$transitions[[1L]]$evidence[[2L]]$path <- patch
  a$transitions[[1L]]$evidence[[2L]]$sha256 <- evidence[[1L]]$sha256; invalid(a)
  writeLines("modified evidence", regression); invalid(approval)
  writeLines("Synthetic regression result for verifier tests only.", regression)
  check(compare()$qualification_pass)
  unlink(regression); invalid(approval)
  writeLines("Synthetic regression result for verifier tests only.", regression)

  # A changed successful output is not pre-authorized by unrelated bug fixes.
  changed <- mutate_record(h, name, .liber_extended_record(name, "ok", encode(c(99, -0, NA_real_))))
  check(!compare(candidate = changed)$comparison_pass)
  a <- make_approval(b, changed, c(names(manifest$expected_errors$known_failure), name)); invalid(a, candidate = changed)
  compat <- names(manifest$expected_errors$compatibility)[[1L]]
  changed <- mutate_record(h, compat, record(compat))
  a <- make_approval(b, changed, c(names(manifest$expected_errors$known_failure), compat)); invalid(a, candidate = changed)
  known <- names(manifest$expected_errors$known_failure)[[1L]]
  changed <- mutate_record(h, known, b$records[[known]])
  invalid(make_approval(b, changed), candidate = changed)
  changed <- mutate_record(h, name, record(name, "process_failure", "new native exit"))
  check(!compare(candidate = changed)$qualification_pass)

  # Renaming a library/revision or changing DESCRIPTION does not prove a fix.
  same_code <- h; same_code$provenance$packages <- b$provenance$packages
  invalid(make_approval(b, same_code), candidate = same_code)
  same_code$provenance$packages$LibeRation$artifacts[["DESCRIPTION"]] <- .liber_extended_hash("new version only")
  invalid(make_approval(b, same_code), candidate = same_code)
  failed_inputs <- .liber_extended_poison(h, "capture-complete", simpleError("changed inputs"))
  invalid(make_approval(b, failed_inputs), candidate = failed_inputs)

  # A documented crash-to-success correction requires a changed code build.
  crashed <- mutate_record(b, name, record(name, "process_failure", "historical native exit"))
  original_crash <- crashed$records[[name]]
  a <- make_approval(crashed, h, c(names(manifest$expected_errors$known_failure), name))
  result <- compare(crashed, h, a)
  check(result$qualification_pass)
  check(!result$preservation_pass)
  check(identical(crashed$records[[name]], original_crash))
  partial <- function(x) {
    x$selected <- known; x$records <- x$records[known]
    x$events <- Filter(function(e) e$case == known, x$events); x
  }
  pb <- partial(b); ph <- partial(h)
  result <- .liber_extended_compare(pb, ph, manifest, make_approval(pb, ph, known))
  check(result$comparison_pass)
  check(!result$qualification_pass)

  # Exercise the actual command-line verdicts against synthetic captures; no
  # LibeR namespaces or fits run in these bounded comparison subprocesses.
  base_file <- file.path(scratch, "baseline.rds")
  candidate_file <- file.path(scratch, "candidate.rds")
  approval_file <- file.path(scratch, "approval.json")
  report_file <- file.path(scratch, "comparison.rds")
  saveRDS(b, base_file, version = 3L); saveRDS(h, candidate_file, version = 3L)
  jsonlite::write_json(approval, approval_file, auto_unbox = TRUE, pretty = TRUE)
  before <- vapply(c(base_file, candidate_file), .liber_extended_file_hash, character(1))
  command <- function(extra) processx::run(file.path(R.home("bin"), "Rscript"),
    c("--vanilla", file.path(root, "tools", "refactor-extended-identity.R"),
      "--action=compare", paste0("--root=", root), paste0("--baseline=", base_file),
      paste0("--candidate=", candidate_file), extra),
    error_on_status = FALSE, timeout = 20000)
  cli <- command("--check=qualification")
  check(cli$status == 1L)
  cli <- command(c("--check=preservation", paste0("--approvals=", approval_file)))
  check(cli$status == 1L)
  cli <- command(c("--check=qualification", paste0("--approvals=", approval_file), paste0("--report=", report_file)))
  check(cli$status == 0L)
  report <- readRDS(report_file)
  check(!report$preservation_pass && report$qualification_pass)
  check(identical(report$approval_source$sha256, .liber_extended_file_hash(approval_file)))
  for (path in c(base_file, candidate_file, report_file, approval_file, patch, regression)) {
    cli <- command(c("--check=qualification", paste0("--approvals=", approval_file), paste0("--report=", path)))
    check(cli$status != 0L && grepl("new comparison report", cli$stderr, fixed = TRUE))
  }
  # A file containing JSON null decodes to R NULL. Supplying it explicitly
  # must fail even for an otherwise strictly passing comparison.
  writeLines("null", approval_file)
  cli <- command(paste0("--approvals=", approval_file))
  check(cli$status != 0L && grepl("null document", cli$stderr, fixed = TRUE))
  check(identical(before, vapply(c(base_file, candidate_file), .liber_extended_file_hash, character(1))))
}
approval_checks()
message("Extended numerical gate verifier checks passed: ", checks, " assertions; no fits executed.")
