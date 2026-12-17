#' Authenticated multi-tenant LibeRties server core
#'
#' This object is the transport-independent server boundary used by a local
#' test host and, later, the HTTP adapter. Every job operation derives the user
#' namespace from the bearer token; callers cannot nominate another tenant.
#'
#' @export
LibeRServer <- R6::R6Class(
  "LibeRServer",
  public = list(
    #' @field root Normalized persistent server storage directory.
    root = NULL,
    #' @field max_workers_per_user Host-level simultaneous-worker ceiling per tenant.
    max_workers_per_user = NULL,
    #' @field executor Worker execution backend shared by all tenant queues.
    executor = NULL,

    #' @description
    #' Create or reopen the transport-independent server core.
    #' @param root Persistent server storage directory.
    #' @param max_workers_per_user Host-level simultaneous-worker ceiling per tenant.
    #' @param executor Optional [ls_systemd_executor()], [ls_slurm_executor()],
    #'   or [ls_grid_engine_executor()] specification.
    #' @return A new `LibeRServer` object.
    initialize = function(root = .ls_default_root(), max_workers_per_user = 2L,
                          executor = NULL) {
      self$root <- .ls_ensure_dir(root)
      self$executor <- .ls_executor(executor)
      self$max_workers_per_user <- as.integer(max_workers_per_user)
      if (length(self$max_workers_per_user) != 1L || is.na(self$max_workers_per_user) ||
          self$max_workers_per_user < 1L) {
        .ls_stop("`max_workers_per_user` must be a positive integer.")
      }
      private$queues <- new.env(parent = emptyenv())
      .ls_registry_path(self$root)
    },

    #' @description
    #' Authenticate a bearer token without exposing credential material.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param scope Optional required API permission.
    #' @return User metadata and effective limits.
    authenticate = function(token, scope = NULL) .ls_authorize(self$root, token, scope),

    #' @description
    #' Submit a job to the authenticated user's isolated queue.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param job A job created by [ls_job()].
    #' @param start Start available work immediately.
    #' @param idempotency_key Optional authenticated-user-scoped retry key.
    #' @return The durable job identifier, invisibly.
    submit = function(token, job, start = TRUE, idempotency_key = NULL) {
      auth <- self$authenticate(token, "jobs:write")
      if (!inherits(job, "liber_job")) .ls_stop("`job` must be created by ls_job().")
      queue <- private$queue_for(auth)
      key <- .ls_idempotency_key(idempotency_key)
      id <- queue$submit(
        job, start = start, idempotency_key = key
      )
      replayed <- isTRUE(attr(id, "idempotent_replay", exact = TRUE))
      # The submitter may only hold write scope. Report uncertainty without
      # granting a separate HTTP metadata read or exposing a scheduler ID.
      if (self$executor$type %in% c("slurm", "grid_engine")) {
        metadata <- queue$status(id)
        if (!identical(metadata$status, "queued")) attr(id, "job_status") <- metadata$status
        if (.ls_scheduler_pending(metadata)) {
          attr(id, "scheduler_state") <- metadata$scheduler_state
        }
      }
      .ls_audit_append(
        self$root,
        if (replayed) "job_submission_replayed" else "job_submitted",
        auth$username,
        list(
          id = unname(as.character(id)), type = job$type,
          idempotency_key_sha256 = if (is.null(key)) "" else
            unname(paste0(openssl::sha256(charToRaw(key))))
        )
      )
      id
    },

    #' @description
    #' Poll the authenticated user's queue.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param start Start available work immediately.
    #' @return The current job table, invisibly.
    poll = function(token, start = TRUE) {
      auth <- self$authenticate(token, "jobs:read")
      private$queue_for(auth)$poll(start = start)
    },

    #' @description
    #' List jobs for the authenticated user.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @return A data frame of durable jobs.
    list = function(token) {
      auth <- self$authenticate(token, "jobs:read")
      private$queue_for(auth)$list()
    },

    #' @description
    #' Read metadata for one authenticated-user job.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param id Durable job identifier.
    #' @return A named metadata list.
    status = function(token, id) {
      auth <- self$authenticate(token, "jobs:read")
      private$queue_for(auth)$status(id)
    },

    #' @description
    #' Read and size-check one completed result.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param id Durable job identifier.
    #' @return The deserialized result object.
    result = function(token, id) {
      auth <- self$authenticate(token, "jobs:read")
      result <- private$queue_for(auth)$result(id)
      bytes <- length(serialize(result, NULL, version = 3))
      if (bytes > auth$limits$max_result_mb * 1024^2) {
        .ls_stop("Result exceeds this user's max_result_mb download limit.")
      }
      result
    },

    #' @description
    #' Read a worker log for an authenticated-user job.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param id Durable job identifier.
    #' @param stream Standard-output or standard-error stream.
    #' @return A character vector containing log lines.
    logs = function(token, id, stream = c("stdout", "stderr")) {
      auth <- self$authenticate(token, "jobs:read")
      private$queue_for(auth)$logs(id, stream = match.arg(stream))
    },

    #' @description
    #' Cancel an authenticated-user job.
    #' @param token Bearer token issued by [ls_user_create()].
    #' @param id Durable job identifier.
    #' @return `TRUE` when cancellation changed the job state and `FALSE` when
    #'   the job was already terminal, invisibly.
    cancel = function(token, id) {
      auth <- self$authenticate(token, "jobs:write")
      cancelled <- private$queue_for(auth)$cancel(id)
      if (isTRUE(cancelled)) {
        .ls_audit_append(self$root, "job_cancelled", auth$username, list(id = id))
      }
      cancelled
    }
  ),
  private = list(
    queues = NULL,
    queue_for = function(auth) {
      username <- auth$username
      if (!exists(username, envir = private$queues, inherits = FALSE)) {
        workers <- min(self$max_workers_per_user, auth$limits$max_concurrent_jobs)
        assign(username, ls_local_queue(
          self$root, username, workers, limits = auth$limits,
          executor = self$executor
        ), envir = private$queues)
      }
      queue <- get(username, envir = private$queues, inherits = FALSE)
      queue$limits <- auth$limits
      queue$max_workers <- min(
        self$max_workers_per_user, auth$limits$max_concurrent_jobs
      )
      queue
    }
  )
)

#' Create the authenticated LibeRties server core
#' @param root Persistent server storage root.
#' @param max_workers_per_user Host-level worker ceiling per tenant.
#' @param executor Optional [ls_systemd_executor()], [ls_slurm_executor()], or
#'   [ls_grid_engine_executor()] specification.
#' @return A `LibeRServer` object.
#' @examples
#' server <- ls_server(tempfile("liberties-server-"))
#' server$root
#' @export
ls_server <- function(root = .ls_default_root(), max_workers_per_user = 2L,
                      executor = NULL) {
  LibeRServer$new(root, max_workers_per_user, executor = executor)
}
