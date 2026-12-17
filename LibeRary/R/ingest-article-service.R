# One article's application workflow, independent of batch iteration and Shiny.
# Ports keep metadata/acquisition, document preparation, LLM extraction and
# publication observable in deterministic offline tests.
.library_article_ports <- function() list(
  metadata = ingest_entrez_fetch_metadata,
  prepare = ingest_document_bundle,
  extract = ingest_dual_extract,
  publish = ingest_publish_catalog_entry,
  artifacts = .library_article_artifacts,
  published = .library_article_publication_present
)

.library_terminal_decision <- function(decision, header) {
  required <- c("status", "completed_at", "model_present", "audit_artifact")
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (!is.list(decision) || anyDuplicated(names(decision)) ||
      !all(required %in% names(decision)) || !identical(decision[names(header)], header) ||
      !scalar(header$source_sha256) || !scalar(decision$completed_at) ||
      !scalar(decision$status) ||
      !identical(decision$audit_artifact, "extraction-audit.json")) return(FALSE)
  if (isTRUE(decision$model_present)) {
    return(decision$status %in% c("machine_consistent", "machine_adjudicated", "needs_review"))
  }
  # JSON null explicitly records unresolved presence. A missing field does
  # not establish either exclusion or review.
  (identical(decision$model_present, FALSE) &&
     decision$status %in% c("excluded_no_model", "needs_review")) ||
    (is.null(decision$model_present) && identical(decision$status, "needs_review"))
}

.library_process_article <- function(row, cfg, resume, adjudicate, overwrite,
                                     log, article_prog,
                                     ports = .library_article_ports()) {
  pmid <- as.character(row$pmid[[1L]])
  entry_id <- paste0("pmid_", pmid)
  article_prog(0.02, sprintf("PMID %s \u2014 retrieving metadata (network/cache)", pmid),
               1L, pmid = pmid, stage = "metadata")
  metadata <- ports$metadata(pmid, cfg = cfg, use_cache = TRUE)[[pmid]]
  if (is.null(metadata)) metadata <- list(
    pmid = pmid, title = as.character(row$title[[1L]] %||% ""), abstract = "",
    doi = as.character(row$doi[[1L]] %||% ""), journal = as.character(row$publisher[[1L]] %||% ""),
    year = as.character(row$year[[1L]] %||% ""), pmcid = as.character(row$pmcid[[1L]] %||% ""),
    authors = character()
  )
  candidate <- as.character(row$local_path[[1L]] %||% "")
  pdf <- if (nzchar(candidate) && file.exists(candidate)) candidate else
    file.path(cfg$inbox_dir, pmid, "article.pdf")
  if (!file.exists(pdf)) {
    article_prog(1, sprintf("PMID %s \u2014 awaiting PDF", pmid), 8L, pmid = pmid,
                 stage = "awaiting_pdf", status = "done")
    return(list(pmid = pmid, status = "awaiting_pdf", skipped = TRUE,
                message = "Acquire the PDF before full-text processing."))
  }
  article_prog(0.08, sprintf("PMID %s \u2014 Docling parsing and PDF rendering (CPU)", pmid),
               2L, pmid = pmid, stage = "document_preparation")
  bundle <- ports$prepare(metadata, pdf, cfg)
  artifacts <- ports$artifacts(bundle)
  article_prog(0.23, sprintf("PMID %s \u2014 document bundle ready (CPU/disk)", pmid),
               3L, pmid = pmid, stage = "document_preparation")
  decision_path <- artifacts$decision_path
  header <- list(
    schema_version = LIBRARY_SCHEMA_VERSION,
    pipeline = if (isTRUE(cfg$deliberative$enabled)) {
      "evidence_led_deliberative"
    } else "dual_lane_one_shot",
    pipeline_version = LIBRARY_PROMPT_VERSION,
    source_sha256 = bundle$source$sha256,
    pmid = pmid
  )
  if (isTRUE(resume) && artifacts$has_decision()) {
    old <- artifacts$read_decision()
    if (.library_terminal_decision(old, header) && artifacts$has_audit() &&
        (!isTRUE(old$model_present) ||
          (ports$published %||% .library_article_publication_present)(
            entry_id, cfg$catalog_dir, bundle, attr(old, "decision_sha256")))) {
      article_prog(1, sprintf("PMID %s \u2014 reused completed article decision", pmid),
                   8L, pmid = pmid, stage = "reused", status = "done")
      return(c(old, list(skipped = TRUE, reused = TRUE)))
    }
  }
  # A forced new run invalidates the old decision even if interrupted before
  # its new audit or final decision is written. No temporary file is created.
  header$attempt_id <- basename(tempfile("article-"))
  artifacts$write_decision(c(header, list(status = "processing")))
  dual <- ports$extract(
    metadata, bundle, cfg, adjudicate = adjudicate,
    progress = function(value, message, stage) {
      article_prog(0.23 + 0.61 * value, sprintf("PMID %s \u2014 %s", pmid, message),
                   4L + as.integer(value >= 0.34) + as.integer(value >= 0.66) +
                     as.integer(value >= 0.71),
                   pmid = pmid, stage = stage)
    }
  )
  article_prog(0.86, sprintf("PMID %s \u2014 saving extraction audit and decision (disk)", pmid),
               7L, pmid = pmid, stage = "audit")
  artifacts$write_audit(dual$audit)
  lane_issues <- list()
  for (lane in c("text", "vision")) {
    lane_result <- dual[[lane]]
    retries <- suppressWarnings(as.integer(lane_result$audit$retry_count %||% 0L))
    if (isTRUE(lane_result$available) && length(retries) && is.finite(retries[[1L]]) && retries[[1L]] > 0L) {
      log(sprintf("PMID %s %s lane recovered after %d structured-output retry/retries",
                  pmid, lane, retries[[1L]]), "INFO")
    }
    if (!isTRUE(lane_result$available)) {
      issue <- as.character(lane_result$error %||% paste(lane, "lane unavailable"))[[1L]]
      lane_issues[[lane]] <- issue
      log(sprintf("PMID %s %s lane unavailable: %s", pmid, lane, issue), "WARN")
    }
  }
  confirmed_absent <- identical(dual$model_present, FALSE) &&
    dual$status %in% c("machine_consistent", "machine_adjudicated")
  status <- if (confirmed_absent) "excluded_no_model" else dual$status
  decision <- c(header, list(
    triage_tier = if ("triage_tier" %in% names(row)) as.character(row$triage_tier[[1L]]) else "",
    status = status,
    model_present = dual$model_present,
    comparison = dual$comparison,
    adjudication = dual$adjudication$result %||% NULL,
    independence_policy = dual$independence_policy %||%
      dual$audit$independence_policy %||% "unknown",
    independent_models = dual$independent_models %||% NA,
    independence_gate_passed = dual$independence_gate_passed %||%
      dual$audit$independence_gate_passed %||% NA,
    warning = dual$warning,
    lane_issues = lane_issues,
    audit_artifact = "extraction-audit.json",
    completed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
  ))
  decision_sha256 <- artifacts$write_decision(decision)
  if (confirmed_absent) {
    log(sprintf("PMID %s excluded: no recoverable model", pmid), "INFO")
    article_prog(1, sprintf("PMID %s \u2014 no recoverable model", pmid), 8L,
                 pmid = pmid, stage = "complete", status = "done")
    return(c(decision, list(decision_path = decision_path, skipped = FALSE)))
  }
  if (!isTRUE(dual$model_present)) {
    log(sprintf("PMID %s needs review before model-presence decision", pmid), "WARN")
    article_prog(1, sprintf("PMID %s \u2014 review required", pmid), 8L,
                 pmid = pmid, stage = "complete", status = "done")
    return(c(decision, list(decision_path = decision_path, skipped = FALSE)))
  }
  catalog_status <- if (identical(dual$status, "needs_review")) "review" else dual$status
  assessment <- list(
    method = if (isTRUE(cfg$deliberative$enabled)) {
      "deliberative_dual_lane_reconciliation"
    } else "dual_lane_reconciliation",
    comparison = dual$comparison,
    adjudication = dual$adjudication$result %||% list(status = "not_required"),
    extraction_independence = list(
      policy = dual$independence_policy %||%
        dual$audit$independence_policy %||% "unknown",
      independent_models = dual$independent_models %||% NA,
      gate_passed = dual$independence_gate_passed %||%
        dual$audit$independence_gate_passed %||% NA
    ),
    machine_status = dual$status,
    human_validated = FALSE
  )
  article_prog(0.93, sprintf("PMID %s \u2014 catalogue and reproduction planning (CPU/disk)", pmid),
               8L, pmid = pmid, stage = "publication")
  bundle$article_decision_sha256 <- decision_sha256
  publication <- ports$publish(
    metadata, dual$extraction, cfg, status = catalog_status,
    raw_llm = dual$audit, library_id = entry_id, assessment = assessment,
    overwrite = overwrite, document_bundle = bundle
  )
  log(sprintf("Published %s (%s)", entry_id, catalog_status), "INFO")
  article_prog(1, sprintf("PMID %s \u2014 published", pmid), 8L,
               pmid = pmid, stage = "complete", status = "done")
  c(publication, decision, list(decision_path = decision_path, skipped = FALSE))
}
