test_that("clinical application ports are lazy at construction", {
  fail <- function(...) stop("unexpected port access")
  expect_type(.lator_application_repository(fail), "list")
  expect_type(.lator_therapy_service(
    stop("state forced"), stop("repository forced"), list(), list(), list(),
    fail, fail
  ), "list")
  expect_type(.lator_evidence_service(stop("state forced"), list(), list(), fail, fail), "list")
  expect_type(.lator_workflow_service(stop("state forced"), list(), list(), list(), fail, fail), "list")
})

test_that("evidence commands preserve medication checks and save before invalidation", {
  patient <- lator_patient_medication_add(lator_patient_new("patient"), "Drug A")
  state <- new.env(parent = emptyenv())
  state$patient_id <- "patient"
  effects <- character()
  repository <- list(
    patient_get = function(id) patient,
    patient_save = function(value, ...) {
      effects <<- c(effects, "save")
      patient <<- value
      patient$revision <<- patient$revision + 1L
      patient
    }
  )
  service <- .lator_evidence_service(
    state, repository,
    list(restore = function(...) effects <<- c(effects, "restore"),
         restore_model = function(...) effects <<- c(effects, "model")),
    function(...) invisible(NULL),
    function() effects <<- c(effects, "invalidate")
  )
  event <- list(type = "dose", time = 0, name = "Drug B", value = "100", unit = "mg")
  expect_error(service$handle("add_event", event), "already added")
  expect_length(effects, 0L)
  event$name <- "Drug A"
  event$steady_state <- TRUE
  expect_error(service$handle("add_event", event), "positive dosing interval")
  event$dosing_interval <- 12
  service$handle("add_event", event)
  expect_identical(effects, c("save", "invalidate", "restore", "model"))
  dose <- utils::tail(patient$events, 1L)[[1L]]
  expect_identical(dose$metadata$ss, 1L)
  expect_equal(dose$metadata$ii, 12)
})

test_that("clinical workflow requests retain policies and reject stale evidence", {
  state <- new.env(parent = emptyenv())
  state$patient_id <- "patient"; state$drug_id <- "drug-a"
  state$model_id <- "model"; state$endpoint_id <- "endpoint"
  state$models <- list(model = list(COVARIATES = "WT"))
  patient <- list(patient_id = "patient", revision = 1L, assessments = list())
  request <- NULL
  effects <- character()
  service <- .lator_workflow_service(
    state,
    list(patient_get = function(id) patient,
         patient_save = function(value, expected_revision, actor) {
           effects <<- c(effects, "save")
           expect_identical(expected_revision, patient$revision)
         }),
    list(endpoints = function() list(endpoint = list(drug = "Drug A"))),
    list(start = function(...) request <<- list(...),
         signal = function() invisible(NULL), notify = function() invisible(NULL)),
    function(...) invisible(NULL), function() effects <<- c(effects, "invalidate")
  )
  service$handle("assess", list(covariate_method = "locf", covariate_max_age = 48))
  expect_identical(request$args$arguments$covariate_policies,
                   list(WT = list(method = "locf", max_age = 48)))
  job <- list(status = "completed", metadata = request$metadata,
              result = list(diagnostics = list(elapsed_total_seconds = 1)))
  state$model_id <- "different-model"
  service$accept(job)
  expect_length(effects, 0L)
  state$model_id <- "model"
  state$endpoint_id <- "different-endpoint"
  service$accept(job)
  expect_length(effects, 0L)
  state$endpoint_id <- "endpoint"
  patient$revision <- 2L
  service$accept(job)
  expect_length(effects, 0L)
  expect_match(state$status$text, "stale posterior", fixed = TRUE)
  patient$revision <- 1L
  service$accept(job)
  expect_identical(effects, c("save", "invalidate"))
  expect_identical(state$status$level, "success")
})

test_that("predictions require current evidence, assessment and candidate selection", {
  state <- new.env(parent = emptyenv())
  state$patient_id <- "patient"
  state$drug_id <- "drug-a"
  state$regimen <- list(assessment_id = "first", summary = data.frame(candidate_id = "candidate"))
  state$selected_candidate <- "candidate"
  patient <- list(revision = 1L, assessments = list(list(assessment_id = "first", analyte = "Drug A")))
  request <- NULL
  service <- .lator_workflow_service(
    state, list(patient_get = function(id) patient), list(),
    list(start = function(...) request <<- list(...),
         signal = function() invisible(NULL), notify = function() invisible(NULL)),
    function(...) invisible(NULL), function() invisible(NULL),
    notify_error = function(...) stop("stale failure was published")
  )
  service$handle("predict_regimen", list())
  job <- list(status = "completed", metadata = request$metadata, result = list(value = 1))
  expect_identical(job$metadata$patient_revision, patient$revision)
  patient$revision <- 2L
  service$accept(job)
  expect_null(state$prediction)
  service$accept(list(status = "failed", metadata = request$metadata, error = "old"))
  patient$revision <- 1L
  patient$assessments[[1L]]$assessment_id <- "second"
  service$accept(job)
  expect_null(state$prediction)
  patient$assessments[[1L]]$assessment_id <- "first"
  service$handle("select_regimen", list(id = "candidate"))
  service$handle("select_regimen", list(id = "candidate"))
  service$accept(job)
  expect_null(state$prediction)
  service$handle("predict_regimen", list())
  job$metadata <- request$metadata
  service$accept(job)
  expect_identical(state$prediction, job$result)
})

test_that("patient projection consumes supplied records without repository reads", {
  patient <- lator_patient_medication_add(lator_patient_new("patient"), "Drug A")
  patients <- data.frame(patient_id = "patient", label = "", study_id = "", revision = 0L)
  read_count <- 0L
  testthat::local_mocked_bindings(
    lator_patient_list = function(workspace) { read_count <<- read_count + 1L; patients },
    lator_patient_get = function(workspace, id) { read_count <<- read_count + 1L; patient },
    .package = "LibeRator"
  )
  expected <- LibeRator:::.lator_gui_payload(list(), "patient", selected_drug = "drug-a")
  read_count <- 0L
  actual <- .lator_workbench_projection(
    patients, patient, patient_id = "patient", selected_drug = "drug-a",
    package_version = as.character(utils::packageVersion("LibeRator"))
  )
  expect_identical(serialize(actual, NULL), serialize(expected, NULL))
  expect_identical(read_count, 0L)
})
