test_that("queued result replay reuses the committed run without changing it", {
  root <- tempfile("liber-import-replay-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  workspace <- nm_workspace(root)
  project <- nm_project_create(workspace, "Queued import")$id
  version <- nm_project_save(workspace, project, label = "Source")
  result <- data.frame(ID = 1, TIME = 1, IPRED = 2)
  first <- nm_project_save_run(
    workspace, project, version, result, label = "Original",
    queue_id = "remote", queue_job_id = "job-1"
  )
  before <- nm_project_list(workspace, project)
  set.seed(19)
  rng <- .Random.seed
  replay <- nm_project_save_run(
    workspace, project, version, result, label = "Retry",
    queue_id = "remote", queue_job_id = "job-1"
  )
  expect_identical(replay, first)
  expect_identical(nm_project_list(workspace, project), before)
  expect_identical(nm_project_load(workspace, project, first)$label, "Original")
  expect_identical(.Random.seed, rng)
  expect_true(nm_workspace_verify(workspace)$valid)
  expect_error(
    nm_project_save_run(workspace, project, version, result, model = "invalid",
                        queue_id = "remote", queue_job_id = "job-1"),
    "must be an nm_model"
  )
  invalid_audit <- result
  attr(invalid_audit, "audit_artifacts") <- list(invalid = TRUE)
  expect_error(
    nm_project_save_run(workspace, project, version, invalid_audit,
                        queue_id = "remote", queue_job_id = "job-1")
  )
  expect_identical(nm_project_list(workspace, project), before)
})

test_that("queued import checks identity after acquiring the project lock", {
  root <- tempfile("liber-import-race-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  workspace <- nm_workspace(root)
  project <- nm_project_create(workspace, "Import race")$id
  version <- nm_project_save(workspace, project)
  result <- data.frame(IPRED = 2)
  # Both sessions observed no run. The competing writer commits between our
  # earlier observation and lock acquisition; this is a deterministic schedule,
  # not a sleep-based concurrency test.
  expect_false(any(nm_project_list(workspace, project)$entry_type == "run"))
  original_lock <- LibeRation:::.nm_workspace_lock
  competing <- NULL
  injecting <- FALSE
  testthat::local_mocked_bindings(
    .nm_workspace_lock = function(workspace, name, ...) {
      if (!injecting) {
        injecting <<- TRUE
        competing <<- nm_project_save_run(
          workspace, project, version, result,
          queue_id = "remote", queue_job_id = "job-1"
        )
      }
      original_lock(workspace, name, ...)
    },
    .package = "LibeRation"
  )
  current <- nm_project_save_run(
    workspace, project, version, result,
    queue_id = "remote", queue_job_id = "job-1"
  )
  expect_identical(current, competing)
  expect_equal(sum(nm_project_list(workspace, project)$entry_type == "run"), 1L)
})

test_that("only complete queue provenance deduplicates and it cannot reparent a run", {
  root <- tempfile("liber-import-identity-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  workspace <- nm_workspace(root)
  project <- nm_project_create(workspace, "Import identity")$id
  version <- nm_project_save(workspace, project)
  other_version <- nm_project_save(workspace, project)
  result <- data.frame(IPRED = 2)
  save <- function(queue = NULL, job = NULL, parent = version) {
    nm_project_save_run(workspace, project, parent, result,
                        queue_id = queue, queue_job_id = job)
  }
  first <- save("remote", "job-1")
  expect_false(identical(save("local", "job-1"), first))
  expect_false(identical(save("remote", "job-2"), first))
  expect_false(identical(save(), save()))
  expect_false(identical(save("remote"), save("remote")))
  expect_error(save("remote", "job-1", other_version), "different model version")
})

test_that("queued replay does not acknowledge a missing committed payload", {
  root <- tempfile("liber-import-integrity-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  workspace <- nm_workspace(root)
  project <- nm_project_create(workspace, "Import integrity")$id
  version <- nm_project_save(workspace, project)
  result <- data.frame(IPRED = 2)
  first <- nm_project_save_run(workspace, project, version, result,
                               queue_id = "remote", queue_job_id = "job-1")
  unlink(file.path(root, "projects", project, "snapshots", paste0(first, ".rds")))
  expect_error(
    nm_project_save_run(workspace, project, version, result,
                        queue_id = "remote", queue_job_id = "job-1"),
    "does not exist"
  )
  expect_equal(sum(nm_project_list(workspace, project)$entry_type == "run"), 1L)
})
