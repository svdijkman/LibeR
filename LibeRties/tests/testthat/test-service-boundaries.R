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

test_that("headless administrator operations reject unauthenticated reads and mutations", {
  root <- tempfile("admin-service-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  allowed <- FALSE
  service <- LibeRties:::.ls_admin_service(root, NULL, function() allowed)
  for (method in c("create", "update", "rotate", "delete", "cancel")) {
    expect_error(service[[method]]("alice"), "administrator authentication required")
  }
  expect_error(service$users(), "administrator authentication required")
  expect_error(service$jobs(data.frame()), "administrator authentication required")
  expect_error(service$logs("alice", "synthetic", data.frame()),
               "administrator authentication required")
  expect_error(service$runtime(data.frame(), data.frame(), "test"),
               "administrator authentication required")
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

test_that("pre-login admin selections and refreshes neither disclose users nor end sessions", {
  root <- tempfile("admin-read-gate-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  ls_user_create(root, "alice", first_name = "Alice", last_name = "Liddell",
                 limits = list(max_concurrent_jobs = 3L, max_storage_mb = 777))
  token <- "a-strong-admin-token-32-characters-xx"
  app <- ls_admin_gui(root, token)
  events <- list(
    list(admin_user_pick = "unknown"), list(admin_user_pick = "alice"),
    list(admin_job_pick = "alice::synthetic"),
    list(refresh_users = 1), list(refresh_jobs = 1), list(cancel_job = 1)
  )
  # Use a fresh session per forged event: an uncaught observer error closes it.
  for (event in events) {
    shiny::testServer(app[["serverFuncSource"]](), {
      sent <- list()
      unlockBinding("sendInputMessage", session)
      session$sendInputMessage <- function(inputId, message) {
        sent[[length(sent) + 1L]] <<- list(id = inputId, message = message)
        invisible(NULL)
      }
      session$flushReact()
      expect_equal(nrow(users()), 0L)
      expect_equal(nrow(jobs()), 0L)
      messages <- utils::capture.output({
        do.call(session$setInputs, event)
        session$flushReact()
      }, type = "message")
      expect_false(any(grepl("Unauthorized", messages, fixed = TRUE)))
      expect_false(session$isClosed())
      expect_length(sent, 0L)
      expect_identical(selected_user(), "")
      expect_identical(selected_job(), "")
    })
  }
  # Positive control: authenticated selection must still populate the edit form.
  shiny::testServer(app[["serverFuncSource"]](), {
    sent <- list()
    unlockBinding("sendInputMessage", session)
    session$sendInputMessage <- function(inputId, message) {
      sent[[length(sent) + 1L]] <<- list(id = inputId, message = message)
      invisible(NULL)
    }
    session$setInputs(admin_token = token, login = 1)
    session$flushReact()
    session$setInputs(admin_user_pick = "unknown")
    session$flushReact()
    sent <- list()
    session$setInputs(admin_user_pick = "alice")
    session$flushReact()
    values <- stats::setNames(lapply(sent, function(item) item$message$value),
                             vapply(sent, `[[`, character(1), "id"))
    expect_length(values, 11L)
    expect_identical(values$edit_first_name, "Alice")
    expect_identical(values$edit_last_name, "Liddell")
    expect_equal(as.numeric(values$edit_storage), 777)
  })
})

test_that("admin authentication loads users lazily without starting job polling", {
  root <- tempfile("admin-lazy-reads-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  ls_user_create(root, "alice", first_name = "Alice")
  original_list <- ls_user_list
  user_reads <- job_reads <- 0L
  local_mocked_bindings(
    ls_user_list = function(root) {
      user_reads <<- user_reads + 1L
      original_list(root)
    },
    .ls_admin_jobs = function(...) {
      job_reads <<- job_reads + 1L
      LibeRties:::.ls_empty_jobs()
    }, .package = "LibeRties"
  )
  token <- "a-strong-admin-token-32-characters-xx"
  app <- ls_admin_gui(root, token)
  shiny::testServer(app[["serverFuncSource"]](), {
    session$flushReact()
    expect_identical(user_reads, 0L)
    expect_identical(job_reads, 0L)
    session$setInputs(admin_token = token, login = 1, admin_section = "Users")
    session$flushReact()
    expect_identical(user_reads, 1L)
    expect_identical(users()$username, "alice")
    expect_identical(job_reads, 0L)
    session$setInputs(refresh_jobs = 1)
    session$flushReact()
    expect_identical(job_reads, 1L)
  })
})

test_that("logout and idle expiry clear cached admin data and block subsequent selections", {
  root <- tempfile("admin-clear-session-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  ls_user_create(root, "alice", first_name = "Alice")
  token <- "a-strong-admin-token-32-characters-xx"
  app <- ls_admin_gui(root, token)
  for (expiry in c("logout", "idle")) {
    shiny::testServer(app[["serverFuncSource"]](), {
      sent <- list()
      unlockBinding("sendInputMessage", session)
      session$sendInputMessage <- function(inputId, message) {
        sent[[length(sent) + 1L]] <<- list(id = inputId, message = message)
        invisible(NULL)
      }
      session$setInputs(admin_token = token, login = 1)
      session$flushReact()
      expect_true(authenticated())
      jobs(data.frame(user = "alice", id = "synthetic", label = "Example",
                      type = "simulate", status = "completed"))
      selected_job("alice::synthetic")
      logs("sensitive synthetic worker log")
      if (identical(expiry, "logout")) {
        session$setInputs(logout = 1)
      } else {
        last_activity(Sys.time() - 31 * 60)
      }
      session$flushReact()
      expect_false(authenticated())
      expect_equal(nrow(users()), 0L)
      expect_equal(nrow(jobs()), 0L)
      expect_identical(selected_user(), "")
      expect_identical(selected_job(), "")
      expect_identical(logs(), "Select a job to view its worker log.")
      sent <- list()
      session$setInputs(admin_user_pick = "alice", admin_job_pick = "alice::synthetic")
      session$flushReact()
      expect_length(sent, 0L)
      expect_identical(selected_user(), "")
      expect_identical(selected_job(), "")
      expect_false(session$isClosed())
    })
  }
})

test_that("admin operations contain failures during their follow-up refresh", {
  root <- tempfile("admin-refresh-error-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  ls_user_create(root, "alice", first_name = "Alice")
  original_list <- ls_user_list
  state <- new.env(parent = emptyenv())
  state$fail_read <- FALSE
  local_mocked_bindings(ls_user_list = function(root) {
    if (state$fail_read) stop("synthetic registry refresh failure")
    original_list(root)
  }, .package = "LibeRties")
  token <- "a-strong-admin-token-32-characters-xx"
  app <- ls_admin_gui(root, token)
  shiny::testServer(app[["serverFuncSource"]](), {
    session$setInputs(admin_token = token, login = 1)
    session$flushReact()
    state$fail_read <- TRUE
    expect_no_error(perform(TRUE, "Saved", refresh = TRUE))
    expect_false(session$isClosed())
    expect_identical(notice()$level, "error")
    expect_match(notice()$message, "synthetic registry refresh failure", fixed = TRUE)
    state$fail_read <- FALSE
    expect_no_error(perform(TRUE, "Saved", after = function() {
      stop("synthetic after-operation failure")
    }))
    expect_false(session$isClosed())
    expect_identical(notice()$level, "error")
    expect_match(notice()$message, "synthetic after-operation failure", fixed = TRUE)
  })
})

test_that("admin login throttling is still shared across sessions", {
  root <- tempfile("admin-login-throttle-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  token <- "a-strong-admin-token-32-characters-xx"
  app <- ls_admin_gui(root, token)
  shiny::testServer(app[["serverFuncSource"]](), {
    for (attempt in seq_len(5L)) {
      session$setInputs(admin_token = "wrong", login = attempt)
      session$flushReact()
      expect_false(authenticated())
    }
    expect_identical(read_login_guard()$failures, 0L)
    expect_gt(as.numeric(difftime(read_login_guard()$locked_until,
                                  Sys.time(), units = "secs")), 0)
    expect_match(notice()$message, "locked for 60 seconds", fixed = TRUE)
  })
  shiny::testServer(app[["serverFuncSource"]](), {
    session$setInputs(admin_token = token, login = 1)
    session$flushReact()
    expect_false(authenticated())
    expect_equal(nrow(users()), 0L)
    expect_match(notice()$message, "temporarily locked", fixed = TRUE)
  })
})
