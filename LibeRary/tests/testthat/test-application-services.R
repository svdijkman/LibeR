test_that("ingest commands capture configuration without retaining mutable caller state", {
  params <- list(job = "process", config_path = NULL, data_dir = tempfile("command-"),
    entrez_email = "researcher@example.test", entrez_api_key = "session-secret",
    indexing_provider = "none", indexing_model = "fixture",
    allow_remote_content = FALSE, manifest = "manifest.csv", limit = 2L)
  command <- LibeRary:::.library_ingest_command(params)
  params$indexing_model <- "changed"
  expect_s3_class(command, "library_ingest_command")
  expect_identical(command$config$llm$indexing$model, "fixture")
  expect_identical(command$config$entrez$email, "researcher@example.test")
  expect_identical(command$config$entrez$api_key, "session-secret")
  expect_false(command$config$llm$allow_remote_content)
  expect_false(dir.exists(command$config$data_dir))
  captured <- NULL
  handlers <- list(process = function(...) { captured <<- list(...); "result" })
  noop <- function(...) NULL
  result <- LibeRary:::.library_execute_ingest(command, noop, noop, noop, handlers)
  expect_identical(result, "result")
  expect_identical(captured[[1L]], "manifest.csv")
  expect_identical(captured$limit, 2L)
  expect_true(captured$resume)
  expect_true(captured$adjudicate)
  expect_identical(captured$article_progress, noop)
})

test_that("ingest sessions enforce one worker and retain rejected cancellation", {
  state <- NULL
  starts <- 0L
  alive <- TRUE
  process <- list(is_alive = function() alive)
  session <- LibeRary:::.library_ingest_session(function() state, function(x) state <<- x,
    launch = function(params) { starts <<- starts + 1L; process },
    cancel_worker = function(supervisor, progress_path, log_path, reason) {
      expect_identical(supervisor, process)
      list(cancelled = FALSE, message = "still alive")
    })
  expect_null(state)
  expect_identical(session$start(list(job = "process")), process)
  expect_error(session$start(list(job = "discover")), "already running")
  expect_identical(starts, 1L)
  expect_false(session$cancel(list(progress = "progress", log = "log"))$cancelled)
  expect_identical(state, process)
  expect_false(session$collect(list())$completed)
})

test_that("worker collection respects durable cancellation and releases the handle", {
  paths <- list(progress = tempfile(fileext = ".json"), log = tempfile())
  on.exit(unlink(unlist(paths)), add = TRUE)
  ingest_write_progress(paths$progress, 0.4, "Stopped", status = "cancelled")
  state <- list(is_alive = function() FALSE,
    read_all_output_lines = function() character(),
    read_all_error_lines = function() character(),
    get_result = function() stop("cancelled workers must not be read"))
  session <- LibeRary:::.library_ingest_session(function() state, function(x) state <<- x)
  collected <- session$collect(paths, notify = function(...) stop("no failure notification"))
  expect_true(collected$completed)
  expect_identical(collected$progress$status, "cancelled")
  expect_null(state)
  expect_false(session$collect(paths)$completed)
})

test_that("worker collection records failure without replacing a published terminal state", {
  paths <- list(progress = tempfile(fileext = ".json"), log = tempfile())
  on.exit(unlink(unlist(paths)), add = TRUE)
  make_process <- function() list(is_alive = function() FALSE,
    read_all_output_lines = function() "worker output",
    read_all_error_lines = function() character(),
    get_result = function() stop("worker disconnected"))
  for (status in c("running", "done")) {
    ingest_write_progress(paths$progress, 0.8, "Published", status = status)
    state <- make_process()
    notices <- character()
    session <- LibeRary:::.library_ingest_session(function() state, function(x) state <<- x)
    outcome <- session$collect(paths, function(message) notices <<- c(notices, message))
    expect_identical(outcome$progress$status, if (status == "running") "error" else "done")
    expect_match(notices, "worker disconnected", fixed = TRUE)
    expect_null(state)
  }
})

test_that("progress and completion projections preserve two scopes and deduplicate refresh", {
  progress <- list(status = "done", updated_at = "time", message = "Complete",
    batch = list(value = 1, message = "Batch complete", status = "done"),
    current = list(value = 0.35, message = "Assessing", status = "running"))
  messages <- LibeRary:::.library_ingest_progress_projection(progress)
  expect_identical(vapply(messages, `[[`, character(1), "scope"), c("batch", "current"))
  expect_identical(vapply(messages, `[[`, numeric(1), "value"), c(100, 35))
  completion <- LibeRary:::.library_ingest_completion_projection(progress, "")
  expect_true(completion$refresh)
  expect_null(LibeRary:::.library_ingest_completion_projection(progress, completion$key))
  progress$status <- "error"
  expect_false(LibeRary:::.library_ingest_completion_projection(progress, "")$refresh)
  progress$status <- "cancelled"
  expect_true(LibeRary:::.library_ingest_completion_projection(progress, "")$refresh)
})

test_that("article artifact repositories retain schemas with no construction I/O", {
  root <- tempfile("article-artifacts-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  repo <- LibeRary:::.library_article_artifacts(list(bundle_path = root))
  expect_false(dir.exists(root))
  expect_false(repo$has_decision())
  dir.create(root)
  decision <- list(schema_version = "1.5.0", status = "needs_review", model_present = NA)
  repo$write_decision(decision)
  repo$write_audit(list(lanes = list()))
  expect_identical(repo$read_decision()$status, "needs_review")
  expect_true(file.exists(file.path(root, "extraction-audit.json")))
})

service_article_fixture <- function() {
  root <- tempfile("article-service-")
  dir.create(root)
  pdf <- file.path(root, "article.pdf")
  writeBin(charToRaw("fixture"), pdf)
  row <- data.frame(pmid = "123", local_path = pdf, title = "Fixture",
    doi = "", publisher = "", year = "", pmcid = "", triage_tier = "high")
  cfg <- LibeRary:::DEFAULT_CONFIG
  cfg$deliberative$enabled <- FALSE
  cfg$reproduction$enabled <- FALSE
  cfg$data_dir <- root
  cfg$inbox_dir <- file.path(root, "inbox")
  cfg$cache_dir <- file.path(root, "cache")
  cfg$catalog_dir <- file.path(root, "catalog")
  dir.create(cfg$catalog_dir)
  file.create(file.path(cfg$catalog_dir, ".skip-packaged-seed"))
  bundle <- list(bundle_path = root, source = list(sha256 = LibeRary:::.library_file_sha256(pdf)))
  list(root = root, row = row, cfg = cfg, bundle = bundle)
}

test_that("article service separates unavailable evidence from confirmed no-model decisions", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  for (present in list(FALSE, NA)) {
    ports <- list(metadata = function(...) list(`123` = list(pmid = "123")),
      prepare = function(...) fixture$bundle,
      extract = function(...) list(model_present = present,
        status = if (isFALSE(present)) "machine_consistent" else "needs_review",
        text = list(available = TRUE), vision = list(available = TRUE), audit = list()),
      publish = function(...) stop("must not publish unsupported presence"),
      artifacts = LibeRary:::.library_article_artifacts)
    value <- LibeRary:::.library_process_article(fixture$row, fixture$cfg,
      FALSE, TRUE, TRUE, function(...) NULL, function(...) NULL, ports)
    expect_identical(value$status, if (isFALSE(present)) "excluded_no_model" else "needs_review")
    expect_true(file.exists(value$decision_path))
    ports$extract <- function(...) stop("must not repeat a non-publication decision")
    again <- LibeRary:::.library_process_article(fixture$row, fixture$cfg,
      TRUE, TRUE, TRUE, function(...) NULL, function(...) NULL, ports)
    expect_true(again$reused)
  }
})

# Exercise the real staged catalogue swap with deterministic offline lanes.
# Interruptions happen outside the publication transaction, leaving only the
# durable files available to a fresh invocation.
service_article_run <- function(fixture, resume = TRUE, interrupt = "", overwrite = TRUE,
                                artifacts = LibeRary:::.library_article_artifacts) {
  metadata <- list(pmid = "123", title = "Fixture", abstract = "", authors = character())
  checkpoint <- function(step) if (identical(step, interrupt)) stop("interrupted ", step)
  ports <- list(metadata = function(...) list(`123` = metadata),
    prepare = function(...) fixture$bundle,
    extract = function(...) {
      checkpoint("extraction")
      list(model_present = TRUE, status = "machine_consistent",
           extraction = ingest_stub_extraction(metadata),
           text = list(available = TRUE), vision = list(available = TRUE),
           audit = list(marker = "offline"))
    },
    publish = function(...) {
      checkpoint("before publication")
      result <- ingest_publish_catalog_entry(...)
      checkpoint("after publication")
      result
    }, artifacts = artifacts)
  LibeRary:::.library_process_article(fixture$row, fixture$cfg,
    resume, TRUE, overwrite, function(...) NULL, function(...) NULL, ports)
}

test_that("article resume retries publication when a saved decision has no catalogue entry", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  expect_error(service_article_run(fixture, interrupt = "before publication"),
               "interrupted before publication")
  expect_true(file.exists(file.path(fixture$root, "decision.json")))
  resumed <- service_article_run(fixture)
  expect_false(isTRUE(resumed$reused))
  expect_identical(resumed$library_id, "pmid_123")
  expect_identical(resumed$version, "1.0.0")
  expect_true(service_article_run(fixture, interrupt = "extraction")$reused)
  unlink(resumed$ctl_path)
  expect_identical(service_article_run(fixture)$version, "1.0.1")
})

test_that("an older revision of the very same PDF cannot acknowledge a new decision", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  first <- service_article_run(fixture)
  manifest <- function() jsonlite::read_json(first$manifest_path)
  receipt <- manifest()$provenance$publication_receipt
  schema <- jsonlite::read_json(system.file(
    "schema", "article-publication-receipt.schema.json", package = "LibeRary", mustWork = TRUE
  ))
  expect_setequal(names(receipt), unlist(schema$required))
  expect_identical(receipt$schema_version, "1.0.0")
  expect_identical(receipt$library_id, first$library_id)
  expect_identical(receipt$version, first$version)
  expect_identical(receipt$decision_sha256, LibeRary:::.library_file_sha256(first$decision_path))
  expect_identical(receipt$model_sha256, LibeRary:::.library_file_sha256(first$ctl_path))

  expect_error(service_article_run(fixture, FALSE, "before publication"),
               "interrupted before publication")
  expect_identical(manifest()$provenance$publication_receipt, receipt)
  decision <- jsonlite::read_json(first$decision_path)
  expect_identical(decision$source_sha256, first$source_sha256)
  expect_false(identical(decision$attempt_id, first$attempt_id))
  expect_error(service_article_run(fixture, overwrite = FALSE), "already exists")
  expect_identical(manifest()$version, "1.0.0")
  second <- service_article_run(fixture)
  expect_identical(second$version, "1.0.1")
  archived <- jsonlite::read_json(file.path(first$entry_dir, "versions", "1.0.0", "manifest.json"))
  expect_identical(archived$provenance$publication_receipt, receipt)
  expect_true(service_article_run(fixture, interrupt = "extraction")$reused)
})

test_that("interruption during extraction retries and interruption after activation reuses", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  first <- service_article_run(fixture)
  expect_error(service_article_run(fixture, FALSE, "extraction"), "interrupted extraction")
  expect_identical(jsonlite::read_json(first$decision_path)$status, "processing")
  expect_error(service_article_run(fixture, interrupt = "after publication"),
               "interrupted after publication")
  expect_true(service_article_run(fixture, interrupt = "extraction")$reused)
  expect_identical(jsonlite::read_json(first$manifest_path)$version, "1.0.1")
  library_review(first$library_id, "review", reviewer = "Fixture", root = fixture$cfg$catalog_dir)
  expect_true(service_article_run(fixture, interrupt = "extraction")$reused)
})

test_that("legacy publication and altered model files cannot satisfy a receipt", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  first <- service_article_run(fixture)
  legacy <- jsonlite::read_json(first$manifest_path)
  legacy$provenance$publication_receipt <- NULL
  LibeRary:::.library_atomic_write(legacy, first$manifest_path)
  expect_identical(service_article_run(fixture)$version, "1.0.1")
  writeLines("changed", first$ctl_path)
  expect_identical(service_article_run(fixture)$version, "1.0.2")
})

test_that("a concurrent decision cannot supply another attempt's receipt", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  original_hash <- NULL
  interleave <- function(bundle) {
    repo <- LibeRary:::.library_article_artifacts(bundle)
    write <- repo$write_decision
    repo$write_decision <- function(decision) {
      hash <- write(decision)
      if (isTRUE(decision$model_present)) {
        original_hash <<- LibeRary:::.library_file_sha256(repo$decision_path)
        decision$attempt_id <- "concurrent-worker"
        write(decision)
      }
      hash
    }
    repo
  }
  result <- service_article_run(fixture, artifacts = interleave)
  receipt <- jsonlite::read_json(result$manifest_path)$provenance$publication_receipt
  expect_identical(receipt$decision_sha256, original_hash)
  expect_false(identical(original_hash, LibeRary:::.library_file_sha256(result$decision_path)))
  expect_error(service_article_run(fixture, interrupt = "extraction"), "interrupted extraction")
})

test_that("only complete decisions can finish an article without publication", {
  header <- list(schema_version = "1.5.0", pmid = "123", source_sha256 = "source",
                 pipeline = "dual_lane_one_shot", pipeline_version = "3.1.0")
  old <- c(header, list(status = "needs_review", model_present = NULL,
                        completed_at = "2026-01-02T00:00:00.000Z",
                        audit_artifact = "extraction-audit.json"))
  terminal <- function(value) LibeRary:::.library_terminal_decision(value, header)
  expect_true(terminal(old))
  for (key in names(old)) expect_false(terminal(old[names(old) != key]), info = key)
  old$model_present <- "false"
  expect_false(terminal(old))
  old$model_present <- FALSE
  old$status <- "machine_consistent"
  expect_false(terminal(old))
  old$status <- "excluded_no_model"
  expect_true(terminal(old))
  old$model_present <- TRUE
  expect_false(terminal(old))
})

test_that("catalogue builders are isolated and failed builds preserve prior revisions", {
  root <- tempfile("catalogue-service-")
  dir.create(file.path(root, "entries"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  repo <- LibeRary:::.library_catalog_repository(root)
  expect_error(repo$revise("fixture", "draft", TRUE, function(stage, prior, version) {
    expect_null(prior)
    expect_identical(version, "1.0.0")
    expect_match(basename(stage), "^\\.fixture-stage-")
    stop("injected build failure")
  }), "injected build failure")
  expect_false(dir.exists(file.path(root, "entries", "fixture")))
  expect_length(list.files(file.path(root, "entries"), all.files = TRUE, no.. = TRUE), 0L)
  expect_false(dir.exists(file.path(root, ".catalog.lock")))
})

test_that("entry detail projections are pure and shared by both catalogue presentations", {
  entry <- list(library_id = "fixture", manifest = list(title = "Fixture",
    status = "review", study = list(keywords = c("PK", "PD")),
    qualification = list(clinical_use = list())))
  view <- LibeRary:::.library_entry_detail_projection(entry,
    list(claims = list(list(id = "claim"))), c("$PK", "CL=THETA(1)"))
  expect_identical(view$id, "fixture")
  expect_identical(view$keywords, "PK, PD")
  expect_identical(view$model_text, "$PK\nCL=THETA(1)")
  expect_identical(view$ledger$claims[[1L]]$id, "claim")
  expect_identical(view$reproduction$status, "not_planned")
})
