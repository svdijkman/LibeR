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
  cfg <- ingest_load_config()
  cfg$deliberative$enabled <- FALSE
  cfg$catalog_dir <- file.path(root, "catalog")
  bundle <- list(bundle_path = root, source = list(sha256 = "source-fixture"))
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
  }
})

test_that("article resume retries publication when a saved decision has no catalogue entry", {
  fixture <- service_article_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  publications <- 0L
  ports <- list(metadata = function(...) list(`123` = list(pmid = "123")),
    prepare = function(...) fixture$bundle,
    extract = function(...) list(model_present = TRUE, status = "machine_consistent",
      extraction = list(), text = list(available = TRUE), vision = list(available = TRUE),
      audit = list()),
    publish = function(...) {
      publications <<- publications + 1L
      if (publications == 1L) stop("injected publication failure")
      entry <- file.path(fixture$cfg$catalog_dir, "entries", "pmid_123")
      dir.create(entry, recursive = TRUE)
      jsonlite::write_json(list(schema_version = "1.5.0", library_id = "pmid_123",
        version = "1.0.0", status = "machine_consistent", title = "Fixture", study = list(),
        model = list(artifact = "model.ctl"),
        provenance = list(source_document_sha256 = "source-fixture")),
        file.path(entry, "manifest.json"), auto_unbox = TRUE)
      writeLines("$PK", file.path(entry, "model.ctl"))
      list(library_id = "pmid_123")
    }, artifacts = LibeRary:::.library_article_artifacts)
  run <- function() LibeRary:::.library_process_article(fixture$row, fixture$cfg,
    TRUE, TRUE, TRUE, function(...) NULL, function(...) NULL, ports)
  expect_error(run(), "injected publication failure")
  expect_true(file.exists(file.path(fixture$root, "decision.json")))
  resumed <- run()
  expect_identical(publications, 2L)
  expect_false(isTRUE(resumed$reused))
  expect_identical(resumed$library_id, "pmid_123")
  expect_true(run()$reused)
  expect_identical(publications, 2L)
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
