# Ingest process adapter: installed/source bootstrap is owned by the worker.
.library_ingest_launch <- function(params) {
  bg <- callr::r_bg(func = ingest_gui_background_worker,
                    args = list(params = params), supervise = TRUE,
                    stdout = "|", stderr = "|")
  if (requireNamespace("LibeRties", quietly = TRUE)) {
    bg <- LibeRties::ls_supervise_process(bg,
      label = paste("LibeRary", params$job, "GUI job"))
  }
  bg
}

# Session state ports are presentation-independent. The GUI supplies reactive
# accessors; tests/CLI can use an ordinary environment. No process starts here.
.library_ingest_session <- function(get, set, launch = .library_ingest_launch,
                                    cancel_worker = .ingest_gui_cancel_worker) {
  list(
    start = function(params) {
      current <- get()
      if (!is.null(current) && current$is_alive()) stop("A job is already running.", call. = FALSE)
      process <- launch(params)
      set(process)
      process
    },
    cancel = function(paths) {
      cancel_worker(get(), paths$progress, paths$log, "Cancelled by user")
    },
    collect = function(paths, notify = function(message) invisible(NULL)) {
      current <- get()
      if (is.null(current) || current$is_alive()) return(list(completed = FALSE))
      .library_collect_ingest_worker(current, paths, function() set(NULL), notify)
    }
  )
}

# Pure presentation messages: article and batch progress retain distinct scopes.
.library_ingest_progress_projection <- function(prog) {
  batch <- prog$batch %||% prog
  messages <- list(list(
    scope = "batch", value = round(100 * as.numeric(batch$value %||% 0)),
    message = batch$message %||% "",
    status = batch$status %||% prog$status %||% "running"
  ))
  current <- prog$current %||% NULL
  if (!is.null(current)) messages <- c(messages, list(list(
    scope = "current", value = round(100 * as.numeric(current$value %||% 0)),
    message = current$message %||% "", status = current$status %||% "idle"
  )))
  messages
}

.library_ingest_completion_projection <- function(prog, previous) {
  if (is.null(prog) || !(prog$status %in% c("done", "error", "cancelled"))) return(NULL)
  key <- paste(prog$status, prog$updated_at %||% "", prog$message %||% "", sep = "|")
  if (identical(key, previous)) return(NULL)
  list(key = key, refresh = prog$status %in% c("done", "cancelled"))
}

.library_collect_ingest_worker <- function(sup, paths, release, notify) {
  child_lines <- tryCatch(
    c(sup$read_all_output_lines(), sup$read_all_error_lines()),
    error = function(e) character()
  )
  child_lines <- child_lines[nzchar(trimws(child_lines))]
  missing_pdf_font <- grepl(
    "^PDF error: No display font for '(Symbol|ArialUnicode)'$",
    trimws(child_lines)
  )
  if (any(missing_pdf_font)) {
    cat(
      sprintf(
        "[%s] WARN: PDF referenced an unavailable display font; pages were rendered, but affected symbols may require review.\n",
        format(Sys.time(), "%H:%M:%S")
      ),
      file = paths$log, append = TRUE
    )
    child_lines <- child_lines[!missing_pdf_font]
  }
  if (length(child_lines)) {
    cat(paste0("[background] ", child_lines, "\n"), file = paths$log, append = TRUE)
  }

  current <- ingest_read_progress(paths$progress)
  if (!is.null(current) && identical(current$status, "cancelled")) {
    release()
    return(list(completed = TRUE, progress = current))
  }
  result <- tryCatch(sup$get_result(), error = identity)
  terminal <- !is.null(current) && current$status %in% c("done", "error", "cancelled")
  if (inherits(result, "error")) {
    message <- paste("Background worker failed:", conditionMessage(result))
    if (!terminal) ingest_write_progress(paths$progress, 0, message, status = "error")
    cat(sprintf("[%s] ERROR: %s\n", format(Sys.time(), "%H:%M:%S"), message),
        file = paths$log, append = TRUE)
    notify(message)
  } else if (is.list(result) && identical(result$ok, FALSE)) {
    message <- as.character(result$error %||% "The background job failed.")
    if (!terminal) ingest_write_progress(paths$progress, 0, message, status = "error")
    notify(message)
  } else if (!terminal) {
    ingest_write_progress(paths$progress, 1, "Complete", status = "done")
  }

  release()
  list(completed = TRUE, progress = ingest_read_progress(paths$progress))
}
