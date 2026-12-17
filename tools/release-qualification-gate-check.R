# Process-level tests of the release qualification wrapper. The reviewed
# comparison uses the real driver with synthetic records. No LibeR namespace,
# model fit or compiler is used.
run_release_gate_checks <- function() {
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  wrapper <- file.path(root, "tools", "release-qualification-check.R")
  validation <- file.path(root, "tools", "refactor-extended-validation.R")
  if (!file.exists(wrapper) || !file.exists(validation)) {
    stop("Run from the LibeR repository root.", call. = FALSE)
  }
  scratch_parent <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  scratch <- tempfile("liber-release-gate-", tmpdir = scratch_parent)
  dir.create(scratch)
  scratch <- normalizePath(scratch, winslash = "/", mustWork = TRUE)
  completed <- FALSE
  on.exit({
    if (completed) {
      # Delete only this test's verified, newly created temporary subtree.
      resolved <- normalizePath(scratch, winslash = "/", mustWork = TRUE)
      key <- function(x) if (.Platform$OS.type == "windows") tolower(x) else x
      if (!identical(key(resolved), key(scratch)) ||
          !startsWith(key(resolved), paste0(key(scratch_parent), "/")) ||
          !startsWith(basename(resolved), "liber-release-gate-")) {
        stop("Refusing to clean an unexpected test directory.", call. = FALSE)
      }
      unlink(resolved, recursive = TRUE)
    } else {
      message("Failed synthetic release-gate fixtures retained at: ", scratch)
    }
  }, add = TRUE)
  checks <- 0L
  assert <- function(value, label, run = NULL) {
    checks <<- checks + 1L
    if (!isTRUE(value)) {
      if (!is.null(run)) cat(paste(tail(run$output, 30L), collapse = "\n"), "\n")
      stop("Release gate verifier failed: ", label, call. = FALSE)
    }
  }
  write_fixture <- function(path, lines) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, path, useBytes = TRUE)
  }
  make_fixture <- function(name) {
    fixture <- file.path(scratch, name)
    dir.create(fixture)
    dir.create(file.path(fixture, "tools"))
    file.copy(validation, file.path(fixture, "tools", "refactor-extended-validation.R"))
    write_fixture(file.path(fixture, "tools", "refactor-extended-cases.R"), c(
      ".liber_extended_cases <- function(root) {",
      "  setNames(rep(list(function() stop('Synthetic fixture must never run a fit.')), 189L),",
      "           sprintf('synthetic/%03d', seq_len(189L)))",
      "}"
    ))
    write_fixture(file.path(fixture, "validation", "benchmark", "scenarios.R"),
                  "# Synthetic fixture input; no model definitions.")
    write_fixture(file.path(fixture, "tools", "refactor-validation.R"),
                  "# Synthetic capture helper input; no package loading.")
    for (file in c("refactor-gate-check.R", "refactor-extended-gate-check.R",
                   "refactor-bit-identity.R", "refactor-extended-identity.R")) {
      write_fixture(file.path(fixture, "tools", file), c(
        "cat('Synthetic qualification step; no numerical work.\\n')",
        "quit(save = 'no', status = 0L)"
      ))
    }
    libraries <- stats::setNames(file.path(fixture, c("base-lib", "candidate-lib")),
                                 c("base", "candidate"))
    for (kind in names(libraries)) for (package in c("LibeRtAD", "LibeRation")) {
      package_path <- file.path(libraries[[kind]], package)
      description <- file.path(package_path, "DESCRIPTION")
      write_fixture(description, c(
        paste("Package:", package), "Version: 0.0.0", "Title: Synthetic Test Fixture",
        "Description: Metadata only, not an installed executable package.",
        "License: MIT", "Encoding: UTF-8"
      ))
      dir.create(file.path(package_path, "Meta"))
      saveRDS(list(DESCRIPTION = read.dcf(description)[1L, ]),
              file.path(package_path, "Meta", "package.rds"))
      write_fixture(file.path(package_path, "R", "synthetic-artifact.rdb"),
                    paste("Non-executable artifact for", kind, package))
    }
    list(root = fixture, base = libraries[["base"]], candidate = libraries[["candidate"]],
         evidence = file.path(fixture, "evidence"))
  }
  snapshot <- function(path) {
    files <- list.files(path, recursive = TRUE, full.names = TRUE, all.files = TRUE,
                         no.. = TRUE)
    files <- files[!dir.exists(files)]
    stats::setNames(as.character(tools::md5sum(files)), substring(files, nchar(path) + 2L))
  }
  run_wrapper <- function(fixture, extra = character(), candidate = fixture$candidate,
                          timeout = 30) {
    log <- tempfile("wrapper-", tmpdir = scratch, fileext = ".log")
    arguments <- c("--vanilla", wrapper,
      paste0("--root=", fixture$root), paste0("--baseline-library=", fixture$base),
      paste0("--candidate-library=", candidate), "--baseline-revision=synthetic-base",
      "--candidate-revision=synthetic-candidate", paste0("--evidence=", fixture$evidence), extra)
    started <- proc.time()[["elapsed"]]
    status <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
      shQuote(arguments), stdout = log, stderr = log, timeout = timeout))
    list(status = as.integer(status), elapsed = proc.time()[["elapsed"]] - started,
         output = readLines(log, warn = FALSE),
         steps = if (file.exists(file.path(fixture$evidence, "steps.rds"))) {
           readRDS(file.path(fixture$evidence, "steps.rds"))
         } else NULL)
  }
  all_steps <- c("original_verifier", "extended_verifier", "original_capture",
                 "original_compare", "extended_baseline", "extended_candidate",
                 "extended_qualification")

  fixture <- make_fixture("same-library")
  result <- run_wrapper(fixture, candidate = file.path(fixture$base, "."))
  assert(result$status != 0L, "same normalized library rejected", result)
  assert(any(grepl("distinct isolated libraries", result$output, fixed = TRUE)),
         "same-library diagnostic", result)
  assert(!dir.exists(fixture$evidence), "same-library rejection creates no evidence")
  message("PASS: identical-library rejection")

  fixture <- make_fixture("plan")
  before <- snapshot(fixture$root)
  result <- run_wrapper(fixture, "--plan=true")
  assert(result$status == 0L, "plan exits successfully", result)
  assert(sum(grepl("^[a-z_]+: ", result$output)) == length(all_steps),
         "plan lists every step", result)
  assert(!dir.exists(fixture$evidence), "plan creates no evidence directory")
  assert(identical(before, snapshot(fixture$root)), "plan leaves all fixture inputs untouched")
  message("PASS: no-write execution plan")

  fixture <- make_fixture("success")
  result <- run_wrapper(fixture)
  assert(result$status == 0L, "positive synthetic control", result)
  assert(identical(names(result$steps), all_steps), "all seven synthetic steps recorded", result)
  assert(all(vapply(result$steps, `[[`, integer(1), "exit_status") == 0L),
         "successful statuses retained")
  assert(any(grepl("qualification: PASS", result$output, fixed = TRUE)),
         "positive control reports pass", result)
  message("PASS: complete synthetic success control")

  # Exercise the actual approval validator and the wrapper's independent
  # replay, substituting only the expensive capture work.
  make_review <- function(fixture, omit_report = FALSE) {
    files <- file.path(fixture$root, "tools")
    driver <- file.path(root, "tools", "refactor-extended-identity.R")
    write_fixture(file.path(files, "refactor-extended-identity.R"), c(
      "args <- commandArgs(trailingOnly = TRUE)",
      "if ('--action=capture' %in% args) {",
      "  stopifnot(!any(startsWith(args, '--approvals=')))",
      "  target <- sub('^--output=', '', args[startsWith(args, '--output=')])",
      "  stopifnot(file.copy(basename(target), target))",
      "} else {",
      if (omit_report) "  quit(status = 0L)" else paste0("  source(", deparse(driver), ")"),
      "}"
    ))
    source(validation, local = TRUE)
    known <- names(.liber_extended_expected_errors()$known_failure)[1L]
    write_fixture(file.path(files, "refactor-extended-cases.R"), c(
      ".liber_extended_cases <- function(root) {",
      paste0("  ids <- c(", deparse(known), ", sprintf('synthetic/%03d', seq_len(188L)))"),
      "  setNames(vector('list', length(ids)), ids)",
      "}"
    ))
    source(file.path(files, "refactor-extended-cases.R"), local = TRUE)
    ids <- names(.liber_extended_cases(fixture$root))
    manifest <- .liber_extended_manifest(fixture$root, ids)
    capture <- function(library, revision, failed) {
      value <- .liber_extended_encode(1)
      records <- setNames(lapply(ids, .liber_extended_record, status = "ok", value = value), ids)
      if (failed) records[[known]] <- .liber_extended_record(known, "error", error = list(
        class = "error", message = manifest$expected_errors$known_failure[[known]]))
      events <- unlist(lapply(ids, function(id) list(
        list(case = id, event = "started", at = "fixture"),
        list(case = id, event = records[[id]]$status, at = "fixture"))), recursive = FALSE)
      list(schema = .liber_extended_schema, manifest = manifest,
           provenance = .liber_extended_provenance(library, revision), selected = ids,
           records = records, events = events, active_case = NULL, integrity_failures = list())
    }
    b <- capture(fixture$base, "synthetic-base", TRUE)
    h <- capture(fixture$candidate, "synthetic-candidate", FALSE)
    saveRDS(b, file.path(fixture$root, "extended-base.rds"))
    saveRDS(h, file.path(fixture$root, "extended-candidate.rds"))
    evidence <- lapply(c("source-change", "regression-result"), function(kind) {
      path <- paste0(kind, ".txt")
      full <- file.path(fixture$root, path)
      write_fixture(full, paste("Synthetic", kind))
      list(kind = kind, path = path, sha256 = .liber_extended_file_hash(full))
    })
    path <- file.path(fixture$root, "review with spaces.json")
    jsonlite::write_json(list(
      schema = 1L, approval_id = "SYNTHETIC", approved_by = "Wrapper fixture",
      approved_at = "2026-12-13T00:00:00Z", rationale = "Test approved comparison.",
      manifest_sha256 = .liber_extended_hash(manifest),
      baseline_build_sha256 = .liber_extended_hash(b$provenance),
      candidate_build_sha256 = .liber_extended_hash(h$provenance),
      transitions = list(list(case = known, from = "known-failure", to = "success",
        baseline_record_sha256 = b$records[[known]]$sha256,
        candidate_record_sha256 = h$records[[known]]$sha256, issue_id = "TEST",
        rationale = "Synthetic transition.", evidence = evidence))), path, auto_unbox = TRUE)
    paste0("--approvals=", path)
  }
  fixture <- make_fixture("review")
  option <- make_review(fixture)
  result <- run_wrapper(fixture, c(option, "--plan=true"))
  assert(result$status == 0L && !dir.exists(fixture$evidence), "approved plan writes nothing", result)
  assert(sum(grepl("--approvals=", result$output, fixed = TRUE)) == 1L &&
         any(grepl("^extended_qualification: .*--approvals=", result$output)), "approval only on comparison")
  result <- run_wrapper(fixture, option)
  assert(result$status == 0L, "reviewed correction passes", result)
  report <- readRDS(file.path(fixture$evidence, "extended-reviewed.rds"))
  inputs <- readRDS(file.path(fixture$evidence, "build-inputs.rds"))
  assert(identical(inputs$approval, report$approval_source), "approval source pinned")
  assert(!report$preservation_pass && report$qualification_pass &&
         sum(report$cases$approved_transition) == 1L, "review cannot change strict preservation")
  fixture$evidence <- file.path(fixture$root, "strict")
  result <- run_wrapper(fixture)
  assert(result$status == 1L, "same correction blocked without approval", result)
  fixture$evidence <- file.path(fixture$root, "earlier-failure")
  write_fixture(file.path(fixture$root, "tools", "refactor-bit-identity.R"), "quit(status=7L)")
  result <- run_wrapper(fixture, option)
  assert(result$status == 1L && result$steps$extended_qualification$exit_status == 0L,
         "approved comparison cannot override a failed original gate", result)
  fixture$evidence <- file.path(fixture$root, "changed")
  write_fixture(file.path(fixture$root, "tools", "refactor-gate-check.R"),
                "writeLines('null', 'review with spaces.json')")
  result <- run_wrapper(fixture, option)
  assert(result$status == 1L && length(result$steps) == 1L &&
         grepl("Approval document changed", result$steps[[1L]]$error), "approval mutation blocks", result)
  fixture$evidence <- file.path(fixture$root, "null")
  result <- run_wrapper(fixture, option)
  assert(result$status != 0L && !dir.exists(fixture$evidence), "null approval rejected before capture", result)
  fixture <- make_fixture("missing-report")
  option <- make_review(fixture, omit_report = TRUE)
  result <- run_wrapper(fixture, option)
  assert(result$status == 1L && result$steps$extended_qualification$exit_status == 1L &&
         !is.null(result$steps$extended_qualification$error),
         "zero child exit without the reviewed report is rejected", result)
  message("PASS: separately reviewed correction and strict controls")

  fixture <- make_fixture("timeout")
  write_fixture(file.path(fixture$root, "tools", "refactor-bit-identity.R"), c(
    "Sys.sleep(20)", "quit(save = 'no', status = 0L)"
  ))
  result <- run_wrapper(fixture, "--step-timeout=2", timeout = 15)
  assert(result$status == 1L, "timed-out step blocks qualification", result)
  assert(identical(names(result$steps), all_steps[1:3]),
         "timeout stops before subsequent steps", result)
  assert(result$steps$original_capture$exit_status == 124L,
         "timeout exit code retained", result)
  assert(result$steps$original_capture$timeout_seconds == 2,
         "configured timeout retained")
  assert(result$elapsed < 15, "timeout is enforced before outer watchdog", result)
  message("PASS: bounded original capture and retained timeout failure")

  fixture <- make_fixture("fixture-mutation")
  write_fixture(file.path(fixture$root, "tools", "refactor-gate-check.R"), c(
    "cat('# changed during child execution\\n', file = 'validation/benchmark/scenarios.R', append = TRUE)",
    "quit(save = 'no', status = 0L)"
  ))
  result <- run_wrapper(fixture)
  assert(result$status == 1L, "fixture mutation blocks qualification", result)
  assert(identical(names(result$steps), all_steps[[1L]]),
         "fixture mutation stops following steps", result)
  assert(result$steps$original_verifier$exit_status == 1L,
         "zero child status overridden by mutation failure")
  assert(grepl("inputs changed", result$steps$original_verifier$error, fixed = TRUE),
         "fixture mutation error retained", result)
  message("PASS: fixture mutation fails closed")

  fixture <- make_fixture("installed-artifact-mutation")
  target <- file.path(fixture$candidate, "LibeRation", "R", "synthetic-artifact.rdb")
  write_fixture(file.path(fixture$root, "tools", "refactor-bit-identity.R"), c(
    paste0("writeLines('changed during child execution', ", deparse(target), ")"),
    "quit(save = 'no', status = 0L)"
  ))
  result <- run_wrapper(fixture)
  assert(result$status == 1L, "installed artifact mutation blocks qualification", result)
  assert(identical(names(result$steps), all_steps[1:3]),
         "artifact mutation stops following steps", result)
  assert(grepl("inputs changed", result$steps$original_capture$error, fixed = TRUE),
         "artifact mutation error retained", result)
  message("PASS: installed artifact mutation fails closed")

  fixture <- make_fixture("failed-step")
  write_fixture(file.path(fixture$root, "tools", "refactor-bit-identity.R"), c(
    "args <- commandArgs(trailingOnly = TRUE)",
    "quit(save = 'no', status = if ('--action=capture' %in% args) 7L else 0L)"
  ))
  result <- run_wrapper(fixture)
  assert(result$status == 1L, "earlier failure cannot be hidden by later successes", result)
  assert(identical(names(result$steps), all_steps), "later synthetic evidence retained")
  assert(result$steps$original_capture$exit_status == 7L,
         "earlier failing status retained")
  assert(result$steps$extended_qualification$exit_status == 0L,
         "last step succeeds without masking earlier failure")
  message("PASS: final success cannot mask earlier failure")

  fixture <- make_fixture("qualified-blocked")
  write_fixture(file.path(fixture$root, "tools", "refactor-extended-identity.R"), c(
    "args <- commandArgs(trailingOnly = TRUE)",
    "quit(save = 'no', status = if ('--action=compare' %in% args) 2L else 0L)"
  ))
  result <- run_wrapper(fixture)
  assert(result$status == 2L, "known non-qualification retains distinct exit status", result)
  assert(result$steps$extended_qualification$exit_status == 2L,
         "comparison non-qualification status retained")
  assert(any(grepl("qualification: BLOCKED", result$output, fixed = TRUE)),
         "non-qualification never reported as pass", result)
  message("PASS: preservation is not release qualification")

  fixture <- make_fixture("invalid-timeout")
  result <- run_wrapper(fixture, "--step-timeout=0")
  assert(result$status != 0L, "zero timeout cannot disable bounds", result)
  assert(!dir.exists(fixture$evidence), "invalid timeout creates no evidence")
  message("PASS: invalid timeout rejected")

  fixture <- make_fixture("existing-evidence")
  dir.create(fixture$evidence)
  write_fixture(file.path(fixture$evidence, "sentinel.txt"), "Previous evidence must survive.")
  before <- snapshot(fixture$root)
  result <- run_wrapper(fixture)
  assert(result$status != 0L, "existing evidence rejected", result)
  assert(identical(before, snapshot(fixture$root)), "existing evidence not overwritten")
  message("PASS: existing evidence retained")

  completed <- TRUE
  message("Release qualification wrapper checks passed: ", checks,
          " assertions; synthetic processes only, no LibeR fits or builds.")
}

run_release_gate_checks()
