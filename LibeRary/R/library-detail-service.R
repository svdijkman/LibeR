# Shared entry-detail read model for catalogue and ingest presentation.
# All filesystem/model reads finish before rendering; projection itself is pure.
.library_entry_detail_query <- function(entry, root,
                                        model = library_model,
                                        read_json = jsonlite::fromJSON) {
  id <- entry$library_id %||% entry$manifest$library_id %||% ""
  ledger_path <- file.path(entry$paths$extraction, "evidence-ledger.json")
  ledger <- if (file.exists(ledger_path)) {
    tryCatch(read_json(ledger_path, simplifyVector = FALSE), error = function(e) NULL)
  } else NULL
  control <- tryCatch(model(id, root), error = function(e) paste("#", conditionMessage(e)))
  .library_entry_detail_projection(entry, ledger, control)
}

.library_entry_detail_projection <- function(entry, ledger, control) {
  m <- entry$manifest
  id <- entry$library_id %||% m$library_id %||% ""
  st <- m$status %||% ""
  keywords <- as.character(unlist(m$study$keywords %||% character()))
  kw_txt <- if (length(keywords)) paste(keywords, collapse = ", ") else "\u2014"
  abstract <- as.character(m$study$abstract %||% "")[[1L]]
  prov <- m$provenance %||% list()
  implementations <- m$model$implementations %||% list()
  implementation <- if (length(implementations)) implementations[[1L]] else list()
  reproduction <- m$qualification$reproduction %||% list(status = "not_planned")
  clinical <- .library_current_clinical_records(
    m$qualification$clinical_use %||% list()
  )
  clinical_status <- unique(vapply(clinical, function(record) {
    as.character(record$status %||% "")
  }, character(1)))
  list(manifest = m, id = id, status = st, keywords = kw_txt,
       abstract = abstract, provenance = prov, implementation = implementation,
       reproduction = reproduction, clinical = clinical,
       clinical_status = clinical_status, ledger = ledger,
       model_text = paste(control, collapse = "\n"))
}
