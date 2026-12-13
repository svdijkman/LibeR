test_that("regimen completion uses the same medication-scoped assessment as submission", {
  for (newer_same_drug in c(FALSE, TRUE)) {
    fixture <- new.env(parent = emptyenv())
    fixture$patient <- list(
      patient_id = "patient", revision = 5L,
      assessments = list(
        list(assessment_id = "assessment-a", analyte = "Drug A"),
        list(assessment_id = "assessment-b", endpoint = list(drug = "Drug B"))
      )
    )
    fixture$submitted <- NULL
    fixture$pending <- list()
    result <- list(assessment_id = "assessment-a", marker = "regimen-result")
    testthat::local_mocked_bindings(
      lator_patient_get = function(workspace, patient_id) fixture$patient,
      .lator_gui_payload = function(...) list(),
      .liber_shared_task_start = function(registry, package, fun, args,
                                         label, metadata, ...) {
        fixture$submitted <- list(args = args, metadata = metadata)
        "task"
      },
      .liber_shared_task_active = function(registry) length(fixture$pending) > 0L,
      .liber_shared_task_poll = function(registry) invisible(NULL),
      .liber_shared_task_take_completed = function(registry) {
        completed <- fixture$pending
        fixture$pending <- list()
        completed
      },
      .liber_shared_task_notify = function(...) invisible(NULL),
      .package = "LibeRator"
    )
    app <- lator_gui(launch.browser = NULL)
    shiny::testServer(app, {
      state$workspace <- list()
      state$patient_id <- "patient"
      state$drug_id <- "drug-a"
      session$flushReact()
      session$setInputs(liberator_workbench_event = list(
        action = "optimise", amounts = "100", intervals = "12", nsim = 2L
      ))
      expect_identical(fixture$submitted$metadata$assessment_id, "assessment-a")
      expect_identical(fixture$submitted$args$arguments$assessment$assessment_id,
                       "assessment-a")
      if (newer_same_drug) {
        # Keep revision equal to isolate the assessment-identity guard from
        # the independent revision-conflict guard.
        fixture$patient$assessments <- c(fixture$patient$assessments, list(
          list(assessment_id = "assessment-a-new", analyte = "Drug A")
        ))
      }
      fixture$pending <- list(list(status = "completed",
                                   metadata = fixture$submitted$metadata,
                                   result = result))
      task_signal(task_signal() + 1L)
      session$flushReact()
      if (newer_same_drug) {
        expect_null(state$regimen)
        expect_match(state$status$text, "stale regimen result was discarded",
                     fixed = TRUE)
      } else {
        expect_identical(state$regimen, result)
        expect_identical(state$status$level, "success")
      }
    })
  }
})
