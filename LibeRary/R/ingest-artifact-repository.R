# Root-bound, schema-preserving document decision/audit repository.
# The pipeline owns decision semantics; this adapter owns artifact locations and
# atomic writes. Construction performs no filesystem access.
.library_article_artifacts <- function(bundle) {
  path <- file.path(bundle$bundle_path, "decision.json")
  list(
    decision_path = path,
    has_decision = function() file.exists(path),
    read_decision = function() jsonlite::read_json(path, simplifyVector = FALSE),
    write_decision = function(decision) .library_atomic_write(decision, path),
    write_audit = function(audit) .library_atomic_write(
      audit, file.path(bundle$bundle_path, "extraction-audit.json"))
  )
}

# A successful extraction decision is not itself a catalogue publication.
# Interrupted publication must be retried rather than silently skipped on resume.
# Existing decision/catalogue schemas are unchanged; source provenance binds the
# artifact check to the article revision actually assessed.
.library_article_publication_present <- function(library_id, root, bundle) {
  manifest <- tryCatch(.library_read_manifest(library_id, root), error = function(e) NULL)
  if (is.null(manifest) ||
      !identical(manifest$provenance$source_document_sha256 %||% "",
                 bundle$source$sha256 %||% "")) return(FALSE)
  artifact <- as.character(manifest$model$artifact %||% "model.ctl")
  length(artifact) == 1L && !is.na(artifact) && identical(basename(artifact), artifact) &&
    file.exists(file.path(.library_entry_dir(library_id, root), artifact))
}
