.library_investigation_cache_path <- function(bundle, stage) {
  directory <- file.path(bundle$bundle_path, "investigation", "stages")
  if (!dir.exists(directory)) dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  file.path(directory, paste0(gsub("[^A-Za-z0-9_.-]", "_", stage), ".json"))
}


# Per-stage storage adapter. Fingerprinting and structured-result validation
# belong to the stage runner; this port owns JSON and failure-audit persistence.
.library_stage_artifacts <- function(bundle, stage) {
  path <- function() .library_investigation_cache_path(bundle, stage)
  failure <- function() sub("[.]json$", ".failure.json", path())
  list(
    path = path,
    exists = function() file.exists(path()),
    read = function() jsonlite::read_json(path(), simplifyVector = FALSE),
    write = function(value) .library_atomic_write(value, path()),
    failure = function(value) .library_atomic_write(value, failure()),
    clear_failure = function() {
      if (file.exists(failure())) unlink(failure(), force = TRUE)
    }
  )
}
