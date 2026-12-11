# Headless durable run-submission use case.
# The intent repository owns job envelopes; the context store owns the client's
# queue-to-workspace associations. Shiny supplies adapters, not business logic.
# Keep persistence and acknowledgement ordering explicit: write intent -> persist
# submitting context -> submit with the same key -> persist queued context ->
# remove intent. Ambiguous responses retain both the key and the recoverable job.

.liber_run_context_key <- function(id, queue_id) {
  paste(queue_id, as.character(id), sep = "::")
}

.liber_run_submission_service <- function(
    intent_repository, context_store, now = .nm_workspace_now,
    wall_time = Sys.time, notify = function(message, level) invisible(NULL)) {
  # Validate the adapter shape without invoking it: GUI getters may require an
  # active reactive consumer, and construction itself must remain side-effect free.
  for (name in c("write", "read", "remove")) {
    if (!is.function(intent_repository[[name]])) {
      .nm_stop("Submission intent repository must provide ", name, "().")
    }
  }
  for (name in c("get", "set", "save")) {
    if (!is.function(context_store[[name]])) {
      .nm_stop("Submission context store must provide ", name, "().")
    }
  }
  if (!is.function(now) || !is.function(wall_time) || !is.function(notify)) {
    .nm_stop("Submission clock and notification adapters must be functions.")
  }
  submission_context_key <- function(key, queue_id) {
    paste(queue_id, "intent", as.character(key), sep = "::")
  }
  submission_due <- function(context, at = wall_time()) {
    if (!identical(as.character(context$status %||% ""), "submitting")) {
      return(FALSE)
    }
    attempted <- suppressWarnings(as.POSIXct(
      as.character(context$submission_attempted_at %||% NA_character_),
      format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"
    ))
    is.na(attempted) ||
      as.numeric(difftime(at, attempted, units = "secs")) >= 30
  }
  attempt_submission <- function(intent_key, q, force = FALSE) {
    contexts <- context_store$get()
    context <- contexts[[intent_key]]
    if (is.null(context) ||
        !identical(as.character(context$status %||% ""), "submitting") ||
        (!isTRUE(force) && !submission_due(context))) return(NULL)
    submission_key <- as.character(context$submission_key %||% "")
    if (!nzchar(submission_key)) {
      .nm_stop("Queued submission intent is missing its idempotency key.")
    }
    context$submission_attempted_at <- now()
    contexts[[intent_key]] <- context
    context_store$set(contexts)
    context_store$save()
    submitted <- tryCatch({
      job <- intent_repository$read(submission_key)
      q$submit(job, idempotency_key = submission_key)
    }, error = identity)
    if (inherits(submitted, "error")) {
      contexts <- context_store$get()
      context <- contexts[[intent_key]] %||% context
      context$submission_error <- conditionMessage(submitted)
      contexts[[intent_key]] <- context
      context_store$set(contexts)
      context_store$save()
      stop(submitted)
    }
    id <- as.character(submitted)
    contexts <- context_store$get()
    context <- contexts[[intent_key]] %||% context
    context$job_id <- id
    context$status <- "queued"
    context$idempotency_key <- submission_key
    context$submission_key <- NULL
    context$submission_attempted_at <- NULL
    context$submission_error <- NULL
    contexts[[intent_key]] <- NULL
    contexts[[.liber_run_context_key(id, context$queue_id)]] <- context
    context_store$set(contexts)
    context_store$save()
    intent_repository$remove(submission_key)
    id
  }
  retry_submission_intents <- function(q, queue_id, force = FALSE) {
    contexts <- context_store$get()
    keys <- names(contexts)
    if (!length(keys)) return(invisible(FALSE))
    keys <- keys[vapply(contexts, function(context) {
      is.list(context) &&
        identical(as.character(context$queue_id %||% ""),
                  as.character(queue_id)) &&
        identical(as.character(context$status %||% ""), "submitting") &&
        (isTRUE(force) || submission_due(context))
    }, logical(1))]
    changed <- FALSE
    for (key in keys) {
      previous <- as.character(
        context_store$get()[[key]]$submission_error %||% ""
      )
      result <- tryCatch(
        attempt_submission(key, q, force = force), error = identity
      )
      if (inherits(result, "error")) {
        message <- conditionMessage(result)
        if (!identical(previous, message)) {
          notify(
            paste("Queued submission acknowledgement is unresolved; it will be retried safely:",
                  message),
            "error"
          )
        }
      } else if (!is.null(result)) {
        notify(paste("Recovered queued submission", result), "info")
        changed <- TRUE
      }
    }
    invisible(changed)
  }
  submit_with_intent <- function(q, job, context) {
    submission_key <- intent_repository$write(job)
    intent_key <- submission_context_key(submission_key, context$queue_id)
    context$job_id <- ""
    context$status <- "submitting"
    context$submission_key <- submission_key
    context$submission_created <- now()
    contexts <- context_store$get()
    contexts[[intent_key]] <- context
    context_store$set(contexts)
    context_store$save()
    attempt_submission(intent_key, q, force = TRUE)
  }
  list(
    submit = submit_with_intent,
    retry = retry_submission_intents,
    attempt = attempt_submission,
    due = submission_due
  )
}
