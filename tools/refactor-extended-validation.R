# Pure contracts for the extended before/after numerical regression gate.
# Preserved outputs and successful qualification are deliberately distinct.
.liber_extended_schema <- 2L

.liber_extended_hash <- function(x) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("The extended gate requires the installed digest package.", call. = FALSE)
  }
  digest::digest(x, algo = "sha256", serializeVersion = 3L)
}

.liber_extended_file_hash <- function(path) {
  digest::digest(file = path, algo = "sha256", serialize = FALSE)
}

.liber_extended_expected_errors <- function() {
  compatibility <- c(
    "BAYES-adaptive-DR/nonmem_compatibility" =
      "Delayed-rejection BAYES is available only in liber_optimized mode.",
    "BAYES-student-t/nonmem_compatibility" =
      "The Laplace-independence BAYES ETA kernel is available only in liber_optimized mode.",
    "BAYES-laplace/nonmem_compatibility" =
      "The Laplace-independence BAYES ETA kernel is available only in liber_optimized mode.",
    "SAEM-fsaem-gaussian/nonmem_compatibility" =
      "The f-SAEM Laplace-independence kernel requires liber_optimized and at least one random effect.",
    "SAEM-fsaem-t/nonmem_compatibility" =
      "The f-SAEM Laplace-independence kernel requires liber_optimized and at least one random effect."
  )
  failures <- unlist(lapply(c("nonmem_compatibility", "liber_optimized"), function(mode) {
    paste0("scenario/", c("three-compartment", "advan6", "advan13"), "/FOCEI/", mode)
  }), use.names = FALSE)
  message <- paste0(
    "The population objective gradient is not finite. Automatic finite-difference ",
    "substitution is disabled because it changes the estimator's derivative contract. ",
    "Resolve the tape/path failure or rerun with `allow_fd_gradient = TRUE` and ",
    "inspect `gradient_fallbacks`."
  )
  list(compatibility = compatibility, known_failure = stats::setNames(rep(message, 6L), failures))
}

# Exact telemetry paths only. Model TIME/time data, timestamps in observations,
# numerical counters, cache-hit flags, versions and array shapes stay in scope.
.liber_extended_timing_paths <- c(
  "/timing/initialization_seconds", "/timing/model_fit_seconds",
  "/timing/covariance_seconds", "/timing/total_seconds", "/timing/wall_total_seconds",
  "/diagnostics/optimizer/elapsed_seconds",
  "/diagnostics/optimizer/objective_initialization_seconds",
  "/diagnostics/phase_timing/seconds", "/diagnostics/phase_timing/total_seconds",
  "/covariance/objective_telemetry/proposal_seconds"
)

.liber_extended_encode <- function(value) {
  ignored <- opaque <- character()
  numeric_leaves <- 0L
  walk <- function(x, path = "", ignore_numeric = FALSE, depth = 0L) {
    if (depth > 256L) stop("Capture nesting exceeds the explicit safety limit at ", path, call. = FALSE)
    if (path %in% .liber_extended_timing_paths) {
      ignored <<- c(ignored, path)
      ignore_numeric <- TRUE
    }
    type <- typeof(x)
    if (type %in% c("environment", "externalptr", "closure", "builtin", "special")) {
      opaque <<- c(opaque, paste0(path, " [", type, "]"))
      return(list(kind = "opaque", type = type, class = class(x)))
    }
    attrs <- attributes(x)
    attr_tree <- if (is.null(attrs)) NULL else lapply(seq_along(attrs), function(i) {
      walk(attrs[[i]], paste0(path, "/@", names(attrs)[[i]]), depth = depth + 1L)
    })
    if (!is.null(attr_tree)) names(attr_tree) <- names(attrs)
    if (type == "NULL") return(list(kind = "null"))
    if (type %in% c("list", "pairlist", "expression")) {
      values <- as.list(x)
      nms <- names(values)
      children <- lapply(seq_along(values), function(i) {
        segment <- if (!is.null(nms) && !is.na(nms[[i]]) && nzchar(nms[[i]])) nms[[i]] else paste0("[", i, "]")
        walk(values[[i]], paste0(path, "/", segment), ignore_numeric, depth + 1L)
      })
      return(list(kind = "container", type = type, attributes = attr_tree, children = children))
    }
    if (type %in% c("language", "symbol")) {
      return(list(kind = "expression", type = type, attributes = attr_tree,
                  text = deparse(x, width.cutoff = 500L, control = "all")))
    }
    if (!type %in% c("logical", "integer", "double", "complex", "character", "raw")) {
      stop("Unsupported captured type at ", path, ": ", type, call. = FALSE)
    }
    data <- switch(type,
      logical = writeBin(as.integer(x), raw(), size = 4L, endian = "little"),
      integer = writeBin(as.integer(x), raw(), size = 4L, endian = "little"),
      double = writeBin(as.double(x), raw(), size = 8L, endian = "little"),
      complex = writeBin(as.complex(x), raw(), size = 16L, endian = "little"),
      character = enc2utf8(as.character(x)), raw = as.raw(x))
    if (type %in% c("logical", "integer", "double", "complex")) {
      if (ignore_numeric) data <- NULL else numeric_leaves <<- numeric_leaves + 1L
    }
    list(kind = if (ignore_numeric && type %in% c("logical", "integer", "double", "complex")) "timing" else "atomic",
         type = type, length = length(x), attributes = attr_tree, data = data)
  }
  tree <- walk(value)
  list(tree = tree, numeric_leaves = numeric_leaves,
       ignored_timing = unique(ignored), opaque = unique(opaque),
       sha256 = .liber_extended_hash(tree))
}

.liber_extended_tree_count <- function(node, depth = 0L) {
  fail <- function() stop("Invalid extended capture: malformed canonical value tree.", call. = FALSE)
  if (depth > 256L || !is.list(node) || length(node$kind) != 1L || !is.character(node$kind)) fail()
  kind <- node$kind
  fields <- switch(kind,
    null = "kind", opaque = c("kind", "type", "class"),
    container = c("kind", "type", "attributes", "children"),
    expression = c("kind", "type", "attributes", "text"),
    atomic = c("kind", "type", "length", "attributes", "data"),
    timing = c("kind", "type", "length", "attributes", "data"), NULL)
  if (is.null(fields) || !identical(names(node), fields)) fail()
  if (kind == "null") return(0L)
  if (length(node$type) != 1L || !is.character(node$type)) fail()
  if (kind == "opaque") {
    if (!node$type %in% c("environment", "externalptr", "closure", "builtin", "special") || !is.character(node$class)) fail()
    return(0L)
  }
  attrs <- node$attributes
  if (!is.null(attrs) && (!is.list(attrs) || is.null(names(attrs)) || anyDuplicated(names(attrs)))) fail()
  count <- if (is.null(attrs)) 0L else sum(vapply(attrs, .liber_extended_tree_count, integer(1), depth = depth + 1L))
  if (kind == "container") {
    if (!node$type %in% c("list", "pairlist", "expression") || !is.list(node$children)) fail()
    return(as.integer(count + sum(vapply(node$children, .liber_extended_tree_count, integer(1), depth = depth + 1L))))
  }
  if (kind == "expression") {
    if (!node$type %in% c("language", "symbol") || !is.character(node$text)) fail()
    return(as.integer(count))
  }
  if (!node$type %in% c("logical", "integer", "double", "complex", "character", "raw") ||
      !is.numeric(node$length) || length(node$length) != 1L || !is.finite(node$length) ||
      node$length < 0 || node$length != floor(node$length)) fail()
  if (kind == "timing") {
    if (!node$type %in% c("logical", "integer", "double", "complex") || !is.null(node$data)) fail()
  } else if (node$type == "character") {
    if (!is.character(node$data) || length(node$data) != node$length) fail()
  } else {
    size <- switch(node$type, logical = 4L, integer = 4L, double = 8L, complex = 16L, raw = 1L)
    if (!is.raw(node$data) || length(node$data) != node$length * size) fail()
    if (node$type != "raw") count <- count + 1L
  }
  as.integer(count)
}

.liber_extended_manifest <- function(root, names) {
  if (length(names) != 189L || anyNA(names) || anyDuplicated(names) || any(!nzchar(names))) {
    stop("The full extended fixture must contain exactly 189 distinct cases.", call. = FALSE)
  }
  sources <- c("tools/refactor-extended-cases.R", "tools/refactor-extended-validation.R",
               "tools/refactor-extended-identity.R", "tools/refactor-validation.R",
               "validation/benchmark/scenarios.R")
  list(schema = .liber_extended_schema, cases = names, seed = 20260713L,
       fixture_sources = stats::setNames(vapply(file.path(root, sources), .liber_extended_file_hash, character(1)), sources),
       expected_errors = .liber_extended_expected_errors(), timing_paths = .liber_extended_timing_paths)
}

.liber_extended_environment <- function() {
  list(R = R.version[c("major", "minor", "platform", "arch", "os")],
       rng = RNGkind(), endian = .Platform$endian,
       soft = extSoftVersion()[intersect(c("BLAS", "LAPACK"), names(extSoftVersion()))],
       locale = Sys.getlocale("LC_NUMERIC"),
       threads = Sys.getenv(c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS")))
}

.liber_extended_provenance <- function(library, revision) {
  if (length(revision) != 1L || is.na(revision) || !nzchar(revision)) {
    stop("Supply --revision=<revision/working-tree label for the installed build>.", call. = FALSE)
  }
  package <- lapply(c("LibeRtAD", "LibeRation"), function(name) {
    path <- normalizePath(file.path(library, name), winslash = "/", mustWork = TRUE)
    files <- c(file.path(path, "DESCRIPTION"),
               list.files(file.path(path, "libs"), full.names = TRUE, recursive = TRUE),
               list.files(file.path(path, "R"), full.names = TRUE, recursive = TRUE))
    files <- files[file.exists(files) & !dir.exists(files)]
    list(path = path, version = as.character(utils::packageVersion(name, lib.loc = library)),
         artifacts = stats::setNames(vapply(files, .liber_extended_file_hash, character(1)), substring(files, nchar(path) + 2L)))
  })
  names(package) <- c("LibeRtAD", "LibeRation")
  list(revision_label = revision, packages = package, environment = .liber_extended_environment())
}

# Rehash at each process boundary; a long capture must not mix installed builds
# or fixture revisions. This detects accidental mutation, not hostile tampering.
.liber_extended_assert_inputs <- function(root, library, manifest, provenance) {
  tryCatch({
    if (!identical(.liber_extended_manifest(root, manifest$cases), manifest)) {
      stop("Fixture sources or capture policy changed.", call. = FALSE)
    }
    if (!identical(.liber_extended_provenance(library, provenance$revision_label), provenance)) {
      stop("Installed package artifacts or execution environment changed.", call. = FALSE)
    }
    invisible(TRUE)
  }, error = function(e) {
    stop(structure(list(message = paste0("Capture input integrity failure: ", conditionMessage(e)),
                        call = NULL),
                   class = c("liber_refactor_input_change", "error", "condition")))
  })
}

.liber_extended_poison <- function(capture, stage, error) {
  entry <- list(stage = stage, class = class(error), message = conditionMessage(error),
                at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"))
  entry$sha256 <- .liber_extended_hash(entry)
  capture$integrity_failures[[length(capture$integrity_failures) + 1L]] <- entry
  capture
}

.liber_extended_assert_resumable <- function(capture) {
  if (length(capture$integrity_failures)) {
    stop("This capture has a retained input-integrity failure and cannot be resumed. Preserve it and use a new evidence file.", call. = FALSE)
  }
  invisible(TRUE)
}

# This sidecar is deliberately outside rotating checkpoints. A clean .previous
# generation must never revive a poisoned completed capture after primary loss.
.liber_extended_integrity_marker <- function(path) {
  paste0(sub("\\.previous$", "", path), ".input-integrity-failed")
}

.liber_extended_assert_evidence_path <- function(path) {
  marker <- .liber_extended_integrity_marker(path)
  if (file.exists(marker)) {
    stop("Retained input-integrity failure marker blocks this capture and its recovery generation: ",
         marker, ". Preserve the evidence and use a new output file.", call. = FALSE)
  }
  invisible(TRUE)
}

.liber_extended_save_capture <- function(value, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (length(value$integrity_failures)) {
    marker <- .liber_extended_integrity_marker(path)
    if (!file.exists(marker)) {
      # Even an interrupted/partial marker write is fail-closed on existence.
      if (!file.create(marker)) stop("Cannot retain input-integrity failure marker.", call. = FALSE)
      saveRDS(value$integrity_failures, marker, version = 3L)
    }
  }
  next_path <- tempfile("extended-next-", tmpdir = dirname(path), fileext = ".rds")
  on.exit(unlink(next_path), add = TRUE)
  saveRDS(value, next_path, version = 3L)
  if (!identical(readRDS(next_path), value)) stop("Capture write verification failed.", call. = FALSE)
  previous <- paste0(path, ".previous")
  if (file.exists(path)) {
    if (file.exists(previous) && unlink(previous) != 0L) stop("Cannot replace previous capture.", call. = FALSE)
    if (!file.rename(path, previous)) stop("Cannot retain previous capture.", call. = FALSE)
  }
  if (!file.rename(next_path, path)) {
    if (file.exists(previous)) file.rename(previous, path)
    stop("Cannot publish capture.", call. = FALSE)
  }
  invisible(path)
}

# callr exposes a status for native exits/timeouts but not always a signal/PID.
# The child writes its own PID before loading packages; missing evidence stays NA.
.liber_extended_process_info <- function(error = NULL, pid_file = NULL) {
  numeric_field <- function(x) {
    if (is.numeric(x) && length(x) == 1L && is.finite(x)) as.double(x) else NA_real_
  }
  pid <- numeric_field(error$pid)
  if (is.na(pid) && !is.null(pid_file) && file.exists(pid_file)) {
    pid <- tryCatch(numeric_field(suppressWarnings(as.numeric(readLines(pid_file, n = 1L, warn = FALSE)))),
                    error = function(e) NA_real_)
  }
  signal <- error$signal
  if (length(signal) != 1L || is.na(signal)) signal <- NA_character_ else signal <- as.character(signal)
  list(exit_status = numeric_field(error$status), pid = pid, signal = signal,
       timed_out = inherits(error, "callr_timeout_error"))
}

.liber_extended_record <- function(case, status, value = NULL, error = NULL,
                                   warnings = list(), issues = character(), process = NULL) {
  if (status == "process_failure" && is.null(process)) process <- .liber_extended_process_info()
  record <- list(case = case, status = status, value = value, error = error,
                 warnings = warnings, qualification_issues = issues, process = process)
  record$sha256 <- .liber_extended_hash(record)
  record
}

.liber_extended_case_policy <- function(name, record, manifest) {
  compatibility <- manifest$expected_errors$compatibility
  known <- manifest$expected_errors$known_failure
  if (record$status == "process_failure") return("process-failure")
  if (record$status == "error") {
    msg <- record$error$message
    if (name %in% names(compatibility) && identical(msg, unname(compatibility[[name]]))) return("expected-rejection")
    if (name %in% names(known) && identical(msg, unname(known[[name]]))) return("known-failure")
    return("unexpected-error")
  }
  if (name %in% names(compatibility)) return("missing-expected-rejection")
  if (length(record$qualification_issues)) return("output-qualification-failure")
  "success"
}

.liber_extended_validate <- function(capture, manifest, complete = TRUE) {
  fail <- function(message) stop("Invalid extended capture: ", message, call. = FALSE)
  top <- c("schema", "manifest", "provenance", "selected", "records", "events", "active_case", "integrity_failures")
  if (!is.list(capture) || !identical(names(capture), top)) fail("top-level schema.")
  if (!identical(capture$schema, .liber_extended_schema) || !identical(capture$manifest, manifest)) fail("fixture manifest mismatch.")
  if (!is.list(capture$provenance) || !identical(names(capture$provenance), c("revision_label", "packages", "environment")) ||
      !is.character(capture$provenance$revision_label) || length(capture$provenance$revision_label) != 1L ||
      !nzchar(capture$provenance$revision_label) ||
      !identical(names(capture$provenance$packages), c("LibeRtAD", "LibeRation")) ||
      !is.list(capture$provenance$environment)) fail("provenance missing.")
  for (package in capture$provenance$packages) {
    if (!is.list(package) || !identical(names(package), c("path", "version", "artifacts")) ||
        length(package$path) != 1L || length(package$version) != 1L || !length(package$artifacts) ||
        anyNA(package$artifacts) || any(!grepl("^[0-9a-f]{64}$", package$artifacts))) fail("package provenance malformed.")
  }
  selected <- capture$selected
  if (!is.character(selected) || !length(selected) || anyNA(selected) || anyDuplicated(selected) ||
      any(!selected %in% manifest$cases) || !identical(selected, manifest$cases[manifest$cases %in% selected])) fail("selected case manifest.")
  actual <- names(capture$records)
  if (!is.list(capture$records) || anyDuplicated(actual) || any(!actual %in% selected) ||
      (length(capture$records) && is.null(actual))) fail("unexpected/duplicate records.")
  if (complete && !setequal(actual, selected)) fail("missing case records.")
  if (!is.list(capture$events)) fail("missing event journal.")
  if (!is.list(capture$integrity_failures)) fail("missing input-integrity journal.")
  for (entry in capture$integrity_failures) {
    if (!is.list(entry) || !identical(names(entry), c("stage", "class", "message", "at", "sha256")) ||
        !is.character(entry$stage) || length(entry$stage) != 1L || !nzchar(entry$stage) ||
        !is.character(entry$class) || !length(entry$class) ||
        !is.character(entry$message) || length(entry$message) != 1L || !nzchar(entry$message) ||
        !is.character(entry$at) || length(entry$at) != 1L ||
        !identical(entry$sha256, .liber_extended_hash(entry[setdiff(names(entry), "sha256")]))) fail("input-integrity journal schema/hash.")
  }
  if (!is.null(capture$active_case) && (length(capture$active_case) != 1L || !capture$active_case %in% selected)) fail("active case.")
  if (complete && !is.null(capture$active_case)) fail("unfinished case; do not treat interruption as success.")
  for (name in actual) {
    r <- capture$records[[name]]
    expected <- c("case", "status", "value", "error", "warnings", "qualification_issues", "process", "sha256")
    if (!is.list(r) || !identical(names(r), expected) || !identical(r$case, name) ||
        !r$status %in% c("ok", "error", "process_failure") || !is.list(r$warnings) ||
        !is.character(r$qualification_issues)) fail(paste(name, "record schema."))
    if (!identical(r$sha256, .liber_extended_hash(r[setdiff(names(r), "sha256")]))) fail(paste(name, "record integrity."))
    if (r$status == "process_failure") {
      p <- r$process
      scalar_number <- function(x) is.double(x) && length(x) == 1L && (is.na(x) || is.finite(x))
      if (!is.list(p) || !identical(names(p), c("exit_status", "pid", "signal", "timed_out")) ||
          !scalar_number(p$exit_status) || !scalar_number(p$pid) ||
          !is.character(p$signal) || length(p$signal) != 1L ||
          !is.logical(p$timed_out) || length(p$timed_out) != 1L || is.na(p$timed_out)) fail(paste(name, "process-failure evidence."))
    } else if (!is.null(r$process)) fail(paste(name, "unexpected process-failure evidence."))
    if (r$status == "ok") {
      if (!is.null(r$error) || !is.list(r$value) ||
          !identical(names(r$value), c("tree", "numeric_leaves", "ignored_timing", "opaque", "sha256")) ||
          !is.integer(r$value$numeric_leaves) || length(r$value$numeric_leaves) != 1L || r$value$numeric_leaves < 1L ||
          !is.character(r$value$ignored_timing) || !is.character(r$value$opaque) ||
          !identical(r$value$sha256, .liber_extended_hash(r$value$tree)) ||
          !identical(r$value$numeric_leaves, .liber_extended_tree_count(r$value$tree))) fail(paste(name, "missing/corrupt output evidence."))
    } else {
      if (!is.null(r$value) || !is.list(r$error) ||
          !identical(names(r$error), c("class", "message")) ||
          !is.character(r$error$class) || !length(r$error$class) ||
          !is.character(r$error$message) || length(r$error$message) != 1L || !nzchar(r$error$message)) fail(paste(name, "error evidence."))
    }
  }
  for (event in capture$events) {
    if (!is.list(event) || !identical(names(event), c("case", "event", "at")) ||
        !event$case %in% selected || !event$event %in% c("started", "ok", "error", "process_failure") ||
        !is.character(event$at) || length(event$at) != 1L) fail("event journal schema.")
  }
  for (name in actual) {
    events <- Filter(function(x) identical(x$case, name), capture$events)
    if (length(events) != 2L || !identical(vapply(events, `[[`, character(1), "event"), c("started", capture$records[[name]]$status))) {
      fail(paste(name, "missing, duplicated, or overwritten execution journal."))
    }
  }
  invisible(TRUE)
}

.liber_extended_first_difference <- function(a, b, path = "result") {
  if (identical(a, b)) return("")
  if (!identical(typeof(a), typeof(b))) return(paste0(path, ": type differs"))
  if (!identical(length(a), length(b))) return(paste0(path, ": length differs"))
  if (!identical(names(a), names(b))) return(paste0(path, ": names/order differ"))
  if (is.list(a)) {
    for (i in seq_along(a)) {
      part <- if (!is.null(names(a)) && nzchar(names(a)[[i]])) names(a)[[i]] else paste0("[", i, "]")
      found <- .liber_extended_first_difference(a[[i]], b[[i]], paste0(path, "/", part))
      if (nzchar(found)) return(found)
    }
  }
  paste0(path, if (is.raw(a)) ": bytes differ" else ": values/attributes differ")
}

# An approval is reviewed evidence about one exact defect correction, never a
# tolerance, wildcard, baseline rewrite, or permission to ignore a new crash.
.liber_extended_validate_approvals <- function(approval, base, candidate, manifest, root = getwd()) {
  fail <- function(message) stop("Invalid defect-transition approval: ", message, call. = FALSE)
  text_scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  hash_scalar <- function(x) text_scalar(x) && grepl("^[0-9a-f]{64}$", x)
  fields <- c("schema", "approval_id", "approved_by", "approved_at", "rationale",
              "manifest_sha256", "baseline_build_sha256", "candidate_build_sha256", "transitions")
  if (!is.list(approval) || !setequal(names(approval), fields) || anyDuplicated(names(approval))) fail("document fields.")
  if (!is.numeric(approval$schema) || length(approval$schema) != 1L || is.na(approval$schema) || approval$schema != 1) fail("schema must be 1.")
  for (field in c("approval_id", "approved_by", "approved_at", "rationale")) {
    if (!text_scalar(approval[[field]])) fail(paste("missing", field))
  }
  utc <- "%Y-%m-%dT%H:%M:%SZ"
  instant <- strptime(approval$approved_at, utc, tz = "UTC")
  if (is.na(instant) || !identical(format(instant, utc, tz = "UTC"), approval$approved_at)) {
    fail("approved_at must be a valid UTC timestamp with ISO-8601 seconds.")
  }
  expected <- list(manifest_sha256 = .liber_extended_hash(manifest),
                   baseline_build_sha256 = .liber_extended_hash(base$provenance),
                   candidate_build_sha256 = .liber_extended_hash(candidate$provenance))
  for (field in names(expected)) {
    if (!hash_scalar(approval[[field]]) || !identical(approval[[field]], expected[[field]])) fail(paste(field, "does not identify these exact inputs."))
  }
  code_artifacts <- function(capture) lapply(capture$provenance$packages, function(package) {
    package$artifacts[grepl("^(R|libs)/", names(package$artifacts))]
  })
  before <- code_artifacts(base); after <- code_artifacts(candidate)
  if (!all(lengths(before) > 0L) || !all(lengths(after) > 0L) || identical(before, after)) {
    fail("installed code artifacts must differ; a renamed library, version-only bump or retry of the same build cannot authorize a defect transition.")
  }
  if (length(base$integrity_failures) || length(candidate$integrity_failures)) fail("input-integrity failures cannot be approved.")
  transitions <- approval$transitions
  if (!is.list(transitions) || !length(transitions)) fail("at least one explicit transition is required.")
  approved <- character()
  evidence_files <- list()
  for (transition in transitions) {
    fields <- c("case", "from", "to", "baseline_record_sha256", "candidate_record_sha256",
                "issue_id", "rationale", "evidence")
    if (!is.list(transition) || !setequal(names(transition), fields) || anyDuplicated(names(transition))) fail("transition fields.")
    name <- transition$case
    if (!text_scalar(name) || !name %in% base$selected || name %in% approved) fail("unknown or duplicate transition case.")
    b <- base$records[[name]]; h <- candidate$records[[name]]
    from <- .liber_extended_case_policy(name, b, manifest)
    to <- .liber_extended_case_policy(name, h, manifest)
    if (!from %in% c("known-failure", "process-failure") || !identical(transition$from, from) ||
        !identical(transition$to, "success") || !identical(to, "success")) {
      fail(paste(name, "must be an explicit known-failure/process-failure to successful-output correction; other transitions are not approvable."))
    }
    if (!identical(transition$baseline_record_sha256, b$sha256) ||
        !identical(transition$candidate_record_sha256, h$sha256)) fail(paste(name, "record hashes differ."))
    for (field in c("issue_id", "rationale")) if (!text_scalar(transition[[field]])) fail(paste(name, "missing", field))
    evidence <- transition$evidence
    if (!is.list(evidence) || length(evidence) < 2L) fail(paste(name, "requires source-change and regression-result evidence."))
    kinds <- paths <- character()
    for (item in evidence) {
      if (!is.list(item) || !setequal(names(item), c("kind", "path", "sha256")) || anyDuplicated(names(item)) ||
          !text_scalar(item$kind) || !item$kind %in% c("source-change", "regression-result", "historical-failure") ||
          !text_scalar(item$path) || !hash_scalar(item$sha256)) fail(paste(name, "evidence fields."))
      path <- item$path
      if (!grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", path)) path <- file.path(root, path)
      path <- normalizePath(path, winslash = "/", mustWork = FALSE)
      if (!file.exists(path) || dir.exists(path) || is.na(file.info(path)$size) || file.info(path)$size < 1 ||
          !identical(.liber_extended_file_hash(path), item$sha256)) fail(paste(name, "evidence file missing, empty or changed:", item$path))
      evidence_files[[path]] <- item$sha256
      kinds <- c(kinds, item$kind)
      paths <- c(paths, path)
    }
    if (!all(c("source-change", "regression-result") %in% kinds)) fail(paste(name, "requires both source-change and regression-result evidence."))
    if (length(intersect(paths[kinds == "source-change"], paths[kinds == "regression-result"]))) {
      fail(paste(name, "source-change and regression-result evidence must be distinct files."))
    }
    approved <- c(approved, name)
  }
  list(approval_id = approval$approval_id, approved_by = approval$approved_by,
       approved_at = approval$approved_at, sha256 = .liber_extended_hash(approval),
       cases = approved, evidence_files = evidence_files)
}

.liber_extended_compare <- function(base, candidate, manifest, approvals = NULL, root = getwd()) {
  .liber_extended_validate(base, manifest)
  .liber_extended_validate(candidate, manifest)
  if (!identical(base$selected, candidate$selected)) stop("Selected manifests differ.", call. = FALSE)
  if (!identical(base$provenance$environment, candidate$provenance$environment)) {
    stop("Fixed-toolchain execution environments differ; capture under the same R/RNG/BLAS/thread settings.", call. = FALSE)
  }
  approval <- if (is.null(approvals)) NULL else
    .liber_extended_validate_approvals(approvals, base, candidate, manifest, root)
  rows <- lapply(base$selected, function(name) {
    b <- base$records[[name]]; h <- candidate$records[[name]]
    bp <- .liber_extended_case_policy(name, b, manifest)
    hp <- .liber_extended_case_policy(name, h, manifest)
    admissible <- c("success", "expected-rejection", "known-failure", "output-qualification-failure")
    equal <- identical(b$status, h$status) && identical(b$value, h$value) &&
      identical(b$error, h$error) && identical(b$warnings, h$warnings) &&
      identical(b$qualification_issues, h$qualification_issues) && identical(b$process, h$process)
    preserved <- equal && bp %in% admissible && hp %in% admissible
    approved <- name %in% approval$cases
    detail <- if (equal) "" else .liber_extended_first_difference(
      b[c("status", "value", "error", "warnings", "qualification_issues", "process")],
      h[c("status", "value", "error", "warnings", "qualification_issues", "process")])
    data.frame(case = name, baseline = bp, candidate = hp, preserved = preserved,
               approved_transition = approved,
               qualified = (preserved || approved) && hp %in% c("success", "expected-rejection"),
               numeric_leaves = if (h$status == "ok") h$value$numeric_leaves else 0L,
               detail = detail,
               stringsAsFactors = FALSE)
  })
  table <- do.call(rbind, rows)
  full <- identical(base$selected, manifest$cases)
  integrity <- !length(base$integrity_failures) && !length(candidate$integrity_failures)
  list(preservation_pass = integrity && all(table$preserved),
       comparison_pass = integrity && all(table$preserved | table$approved_transition),
       qualification_pass = integrity && full && all(table$qualified),
       input_integrity_pass = integrity, full_matrix = full,
       qualification_basis = if (is.null(approval)) "strict-preservation" else "reviewed-defect-transitions",
       transition_approval = approval, cases = table)
}
