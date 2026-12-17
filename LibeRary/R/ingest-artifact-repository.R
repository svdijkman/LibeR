# Root-bound document decision/audit repository.
# The pipeline owns decision semantics; this adapter owns artifact locations and
# atomic writes. Construction performs no filesystem access.
.library_article_artifacts <- function(bundle) {
  path <- file.path(bundle$bundle_path, "decision.json")
  audit <- file.path(bundle$bundle_path, "extraction-audit.json")
  # Hash the same bytes we publish or parse. Reopening the shared pathname
  # for hashing could acknowledge a concurrent worker's decision instead.
  fingerprint <- function(bytes) digest::digest(bytes, algo = "sha256", serialize = FALSE)
  read_decision <- function() {
    bytes <- readBin(path, "raw", n = file.size(path))
    text <- rawToChar(bytes)
    Encoding(text) <- "UTF-8"
    decision <- tryCatch(jsonlite::parse_json(text, simplifyVector = FALSE),
                         error = function(e) NULL)
    if (!is.list(decision)) return(NULL)
    attr(decision, "decision_sha256") <- fingerprint(bytes)
    decision
  }
  write_decision <- function(decision) {
    text <- jsonlite::toJSON(decision, auto_unbox = TRUE, pretty = TRUE,
                             null = "null", digits = NA)
    bytes <- charToRaw(paste0(enc2utf8(text), "\n"))
    .liber_shared_atomic_publish(path, function(temporary) writeBin(bytes, temporary),
                                 prefix = "liberary-", fileext = ".json")
    invisible(fingerprint(bytes))
  }
  list(
    decision_path = path,
    has_decision = function() file.exists(path),
    read_decision = read_decision,
    write_decision = write_decision,
    has_audit = function() file.exists(audit) && !dir.exists(audit),
    write_audit = function(value) .library_atomic_write(value, audit)
  )
}

# Stored inside the staged manifest, so activating the revision also activates
# its receipt. Hash the exact decision bytes and the model, excluding mutable
# human review and qualification fields from the publication identity.
.library_article_receipt <- function(library_id, version, decision_sha256, model_path) {
  if (!is.character(decision_sha256) || length(decision_sha256) != 1L ||
      !isTRUE(grepl("^[0-9a-f]{64}$", decision_sha256))) {
    stop("Invalid article decision SHA-256.", call. = FALSE)
  }
  list(schema_version = "1.0.0", library_id = library_id, version = version,
       decision_sha256 = decision_sha256, model_sha256 = .library_file_sha256(model_path))
}

.library_article_publication_present <- function(library_id, root, bundle, decision_sha256) {
  manifest <- tryCatch(.library_read_manifest(library_id, root), error = function(e) NULL)
  if (!identical(manifest$library_id, library_id) ||
      !is.list(manifest$provenance) || !is.list(manifest$model) ||
      !is.character(manifest$version) || length(manifest$version) != 1L ||
      !nzchar(manifest$version) ||
      !identical(manifest$provenance$source_document_sha256, bundle$source$sha256) ||
      !identical(manifest$model$artifact, "model.ctl")) return(FALSE)
  receipt <- manifest$provenance[["publication_receipt"]]
  if (!is.list(receipt) || !identical(receipt$decision_sha256, decision_sha256)) return(FALSE)
  path <- file.path(.library_entry_dir(library_id, root), "model.ctl")
  if (!file.exists(path) || dir.exists(path)) return(FALSE)
  expected <- .library_article_receipt(library_id, manifest$version, decision_sha256, path)
  identical(receipt[names(expected)], expected)
}
