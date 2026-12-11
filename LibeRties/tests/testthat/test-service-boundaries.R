test_that("identity repository is lazy and transactions expose locked storage ports", {
  root <- tempfile("identity-port-")
  repository <- LibeRties:::.ls_identity_repository(root)
  expect_false(dir.exists(root))
  calls <- character()
  local_mocked_bindings(
    .ls_with_registry_lock = function(root, operation, timeout = 5) {
      calls <<- c(calls, "lock"); on.exit(calls <<- c(calls, "unlock"))
      operation()
    },
    .ls_registry_load = function(root) { calls <<- c(calls, "read"); list(alice = list()) },
    .ls_registry_save = function(root, users) { calls <<- c(calls, "write"); users },
    .package = "LibeRties"
  )
  expect_identical(repository$transaction(function(read, write) {
    users <- read()
    write(users)
  }),
                   list(alice = list()))
  expect_identical(calls, c("lock", "read", "write", "unlock"))
})

test_that("authorization decisions use only snapshots, scopes and the supplied clock", {
  supplied <- LibeRties:::.ls_token_hash("token")
  users <- list(alice = list(token_hash = supplied, enabled = TRUE,
    created = "created", scopes = "jobs:read", expires = "2027-01-01T00:00:00Z"))
  decide <- LibeRties:::.ls_authorization_decision
  clock <- function() as.POSIXct("2026-12-01", tz = "UTC")
  expect_identical(decide(users, supplied, "jobs:read", clock)$username, "alice")
  expect_error(decide(users, supplied, "jobs:write", clock), "scope is insufficient")
  expect_error(decide(users, supplied, now = function() as.POSIXct("2028-01-01", tz = "UTC")),
               "has expired")
  expect_error(decide(users, "different", now = clock), "invalid API token")
  users$alice$enabled <- FALSE
  expect_error(decide(users, supplied, now = clock), "disabled")
})

test_that("HTTP request policy is independent from response and route adapters", {
  policy <- ls_security_policy(requests_per_minute = 2L)
  now <- as.POSIXct("2026-12-01", tz = "UTC")
  service <- LibeRties:::.ls_http_request_policy(policy, function() now)
  request <- list(REMOTE_ADDR = "127.0.0.1")
  expect_true(service$rate(request)$state$allowed)
  expect_true(service$rate(request)$state$allowed)
  expect_false(service$rate(request)$state$allowed)
  now <- now + 60
  expect_true(service$rate(request)$state$allowed)
})

test_that("lifecycle events enforce allowed predecessors without overwriting terminal results", {
  root <- tempfile("lifecycle-port-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  queue <- ls_local_queue(root)
  id <- queue$submit(ls_job("simulate", list(), data.frame(ID = 1)), start = FALSE)
  path <- file.path(root, "users", "local", "jobs", id)
  lifecycle <- LibeRties:::.ls_job_lifecycle(path)
  expect_true(lifecycle$claim())
  expect_false(lifecycle$claim())
  expect_identical(lifecycle$transition("worker_start", list(status = "running"))$status, "running")
  expect_identical(lifecycle$transition("worker_complete", list(status = "completed"))$status, "completed")
  expect_identical(lifecycle$transition("cancel", list(status = "cancelled"))$status, "completed")
  expect_error(lifecycle$transition("account_terminal", list(status = "failed")), "invalid target")
  expect_identical(lifecycle$transition("account_terminal", list(cpu_seconds = 12))$cpu_seconds, 12)
  expect_identical(lifecycle$transition("provenance", list(scheduler_job_id = "123"))$status, "completed")
  lifecycle$release_claim()
  expect_false(dir.exists(file.path(path, ".claimed")))
})

test_that("headless administrator operations reject unauthenticated mutation", {
  root <- tempfile("admin-service-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  allowed <- FALSE
  service <- LibeRties:::.ls_admin_service(root, NULL, function() allowed)
  for (method in c("create", "update", "rotate", "delete", "cancel")) {
    expect_error(service[[method]]("alice"), "administrator authentication required")
  }
  expect_false(dir.exists(root))
  allowed <- TRUE
  created <- service$create("alice")
  expect_identical(service$users()$username, "alice")
  expect_false("token_hash" %in% names(service$users()))
  service$update("alice", first_name = "Alice")
  expect_identical(service$users()$first_name, "Alice")
  expect_true(nzchar(service$rotate("alice")))
  allowed <- FALSE
  expect_error(service$users(), "administrator authentication required")
})

test_that("forged pre-login Shiny mutation inputs cannot create an administrator user", {
  root <- tempfile("admin-forged-input-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  app <- ls_admin_gui(root, "a-strong-admin-token-32-characters")
  shiny::testServer(app[["serverFuncSource"]](), {
    session$setInputs(new_username = "forged", new_enabled = TRUE,
      new_first_name = "", new_last_name = "", new_workers = 1,
      new_queued = 20, new_payload = 100, new_result = 500, new_storage = 5120,
      new_runtime = 86400, new_cpu = 86400, new_memory = 4096, create_user = 1)
    session$flushReact()
    expect_match(paste(as.character(output$notice), collapse = ""),
                 "administrator authentication required", fixed = TRUE)
  })
  expect_equal(nrow(ls_user_list(root)), 0L)
})
