# Durable submission-intent repository.
# Owns the existing on-disk envelope, integrity validation, and typed job codec.
# It knows nothing about Shiny sessions, selected runs, or queue transports.

.liber_submission_key <- function(workspace) {
  entropy <- list(
    workspace = .nm_workspace_path(workspace),
    time = .nm_workspace_now(), pid = Sys.getpid(),
    random = stats::runif(4L)
  )
  paste0(
    "liberation-",
    digest::digest(entropy, algo = "sha256", serialize = TRUE)
  )
}

.liber_submission_path <- function(workspace, key) {
  key <- as.character(key)
  if (length(key) != 1L || is.na(key) ||
      !grepl("^liberation-[a-f0-9]{64}$", key)) {
    .nm_stop("Invalid durable submission key.")
  }
  file.path(
    .nm_workspace_path(workspace), ".liberation", "submissions",
    paste0(key, ".rds")
  )
}

.liber_submission_write <- function(workspace, job, key = NULL) {
  if (!requireNamespace("LibeRties", quietly = TRUE)) {
    .nm_stop("LibeRties is required for durable queued submission.")
  }
  key <- key %||% .liber_submission_key(workspace)
  wire <- LibeRties::ls_job_to_wire(job)
  envelope <- list(
    schema = "liberation.submission-intent", version = 1L,
    key = key, created = .nm_workspace_now(),
    wire_sha256 = digest::digest(wire, algo = "sha256", serialize = TRUE),
    wire = wire
  )
  path <- .liber_submission_path(workspace, key)
  .nm_workspace_atomic_save(envelope, path)
  key
}

.liber_submission_read <- function(workspace, key) {
  if (!requireNamespace("LibeRties", quietly = TRUE)) {
    .nm_stop("LibeRties is required to recover a queued submission.")
  }
  envelope <- .nm_workspace_read(.liber_submission_path(workspace, key))
  valid <- is.list(envelope) &&
    identical(as.character(envelope$schema %||% ""),
              "liberation.submission-intent") &&
    identical(as.integer(envelope$version %||% 0L), 1L) &&
    identical(as.character(envelope$key %||% ""), as.character(key)) &&
    identical(
      as.character(envelope$wire_sha256 %||% ""),
      digest::digest(envelope$wire, algo = "sha256", serialize = TRUE)
    )
  if (!isTRUE(valid)) {
    .nm_stop("Durable queued submission failed integrity validation.")
  }
  LibeRties::ls_job_from_wire(envelope$wire)
}

.liber_submission_remove <- function(workspace, key) {
  path <- .liber_submission_path(workspace, key)
  unlink(c(path, paste0(path, ".previous")), force = TRUE)
  invisible(!file.exists(path))
}

.liber_submission_repository <- function(workspace) {
  # Defer all filesystem and codec work until an operation is invoked. The
  # application service can therefore be constructed without touching a store.
  list(
    write = function(job) .liber_submission_write(workspace, job),
    read = function(key) .liber_submission_read(workspace, key),
    remove = function(key) .liber_submission_remove(workspace, key)
  )
}
