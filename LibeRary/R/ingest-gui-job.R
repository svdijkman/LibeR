#' Background worker for LibeRary GUI jobs
#'
#' @param params List with job settings (see Shiny app).
#' @return List with `ok` and result or error.
#' @export
ingest_gui_worker <- function(params) {
  if (!isTRUE(params$skip_package_load)) {
    if (nzchar(params$lib_path %||% "") && dir.exists(params$lib_path)) {
      if (requireNamespace("devtools", quietly = TRUE)) {
        devtools::load_all(params$lib_path, quiet = TRUE)
      }
    } else if (requireNamespace("LibeRary", quietly = TRUE)) {
      library(LibeRary)
    } else {
      stop("LibeRary is not loaded in this R session.", call. = FALSE)
    }
  }

  command <- .library_ingest_command(params)
  cfg <- command$config

  log <- ingest_make_logger(params$log_path)
  progress <- function(value, message, step = NA_integer_, total = NA_integer_) {
    ingest_write_progress(params$progress_path, value, message, step, total, "running")
  }
  article_progress <- function(value, message, step = NA_integer_, total = NA_integer_,
                               pmid = "", stage = "", status = "running") {
    .ingest_write_current_progress(
      params$progress_path, value, message, step, total, pmid, stage, status
    )
  }

  ingest_write_progress(params$progress_path, 0, "Starting job...", status = "running")
  log(sprintf("Job: %s", params$job), "INFO")

  tryCatch({
    out <- .library_execute_ingest(command, log, progress, article_progress)
    final_msg <- if (identical(params$job, "count") && is.list(out) && nzchar(out$message %||% "")) {
      out$message
    } else {
      "Complete"
    }
    ingest_write_progress(params$progress_path, 1, final_msg, status = "done")
    log("Job finished successfully", "INFO")
    list(ok = TRUE, result = out)
  }, error = function(e) {
    log(conditionMessage(e), "ERROR")
    ingest_write_progress(params$progress_path, 0, conditionMessage(e), status = "error")
    list(ok = FALSE, error = conditionMessage(e))
  })
}

#' Bootstrap a GUI worker in a clean background R session
#'
#' Installed packages must be loaded normally. Only a genuine package source
#' tree should be passed to `devtools::load_all()`; treating an installed package
#' directory as source caused GUI jobs to terminate before their progress/error
#' handlers were available.
#' @param params GUI worker parameters.
#' @return The result from [ingest_gui_worker()].
#' @keywords internal
ingest_gui_background_worker <- function(params) {
  source_root <- isTRUE(params$source_root)
  lib_path <- if (is.null(params$lib_path)) "" else as.character(params$lib_path)[[1L]]

  if (source_root) {
    if (!nzchar(lib_path) || !dir.exists(lib_path)) {
      stop("The LibeRary source directory is unavailable to the background worker.", call. = FALSE)
    }
    if (!requireNamespace("devtools", quietly = TRUE)) {
      stop("Install 'devtools' to run the GUI directly from a LibeRary source tree.", call. = FALSE)
    }
    devtools::load_all(lib_path, quiet = TRUE, compile = FALSE)
  } else if (!requireNamespace("LibeRary", quietly = TRUE)) {
    stop("LibeRary is not installed in the background R session.", call. = FALSE)
  }

  params$skip_package_load <- TRUE
  getExportedValue("LibeRary", "ingest_gui_worker")(params)
}

.ingest_gui_cancel_worker <- function(supervisor, progress_path, log_path,
                                      reason = "Cancelled by user") {
  if (is.null(supervisor) || !is.function(supervisor$is_alive) ||
      !isTRUE(supervisor$is_alive())) {
    return(list(cancelled = FALSE, message = "No background job is running."))
  }
  current <- ingest_read_progress(progress_path)
  value <- suppressWarnings(as.numeric(current$value %||% 0))
  if (!length(value) || !is.finite(value[[1L]])) value <- 0
  killed <- tryCatch(supervisor$kill_tree(), error = identity)
  if (inherits(killed, "error") && isTRUE(supervisor$is_alive())) {
    fallback <- tryCatch(supervisor$kill(), error = identity)
    if (inherits(fallback, "error")) {
      return(list(
        cancelled = FALSE,
        message = paste("Unable to stop the background job:", conditionMessage(fallback))
      ))
    }
  }
  try(supervisor$wait(timeout = 2000L), silent = TRUE)
  if (isTRUE(supervisor$is_alive())) {
    return(list(
      cancelled = FALSE,
      message = "The stop request was sent, but the background process is still running."
    ))
  }
  message <- trimws(as.character(reason %||% "Cancelled by user")[[1L]])
  if (!nzchar(message)) message <- "Cancelled by user"
  ingest_write_progress(
    progress_path, value[[1L]], message,
    step = current$step %||% NA_integer_, total = current$total %||% NA_integer_,
    status = "cancelled"
  )
  if (nzchar(log_path %||% "")) {
    ingest_make_logger(log_path)(message, "WARN")
  }
  list(
    cancelled = TRUE,
    message = message,
    value = max(0, min(1, value[[1L]])),
    killed = if (inherits(killed, "error")) NULL else killed
  )
}
