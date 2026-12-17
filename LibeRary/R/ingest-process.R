#' Process a triaged literature batch into reconciled catalogue entries
#'
#' By default only High and Intermediate probability records are processed.
#' Low-probability records remain in the manifest and can be processed later by
#' setting `tiers = "low"`. Each PDF is converted to a resumable document bundle,
#' independently extracted through text and vision lanes, compared field by
#' field, and automatically adjudicated when necessary.
#'
#' @param manifest Discovery manifest path or data frame.
#' @param cfg LibeRary configuration.
#' @param tiers Triage tiers to process.
#' @param limit Maximum records to process.
#' @param resume Reuse matching terminal decisions. A positive decision also
#'   requires a receipt for the active catalogue revision and its model file.
#'   Missing or mismatched receipts trigger a retry subject to `overwrite`.
#' @param adjudicate Run automatic third-model adjudication.
#' @param overwrite Update an existing catalogue entry.
#' @param continue_on_error Continue remaining articles after an article error.
#' @param log Optional logger.
#' @param progress Optional progress callback.
#' @param article_progress Optional callback for progress within the current
#'   PMID, accepting `value`, `message`, `step`, `total`, `pmid`, `stage`, and
#'   `status`.
#' @return Batch results and summary.
#' @export
ingest_process_batch <- function(manifest, cfg = NULL, tiers = NULL, limit = Inf,
                                 resume = TRUE, adjudicate = TRUE, overwrite = TRUE,
                                 continue_on_error = TRUE, log = NULL, progress = NULL,
                                 article_progress = NULL) {
  log <- log %||% function(...) invisible(NULL)
  prog <- function(value, message, step = NA_integer_, total = NA_integer_) {
    if (!is.null(progress)) progress(value, message, step, total)
  }
  article_prog <- function(value, message, step = NA_integer_, total = 8L,
                           pmid = "", stage = "", status = "running") {
    if (!is.null(article_progress)) {
      article_progress(value, message, step, total, pmid, stage, status)
    }
  }
  cfg <- if (is.character(cfg) && length(cfg) == 1L) ingest_load_config(cfg) else
    if (is.null(cfg)) ingest_load_config() else ingest_validate_config(cfg)
  ingest_ensure_dirs(cfg); .library_initialize_catalog(cfg$catalog_dir)
  df <- if (is.character(manifest) && length(manifest) == 1L && file.exists(manifest)) {
    ingest_read_manifest(manifest)
  } else if (is.data.frame(manifest)) manifest else stop("`manifest` must be a CSV path or data frame.")
  tiers <- tolower(as.character(tiers %||% cfg$triage$first_pass_tiers))
  if (any(!tiers %in% LIBRARY_TRIAGE_TIERS)) stop("Unknown triage tier.", call. = FALSE)
  if ("triage_tier" %in% names(df)) df <- df[tolower(df$triage_tier) %in% tiers, , drop = FALSE]
  df <- df[df$acquisition_class != "skipped", , drop = FALSE]
  if (is.finite(limit) && nrow(df) > as.integer(limit)) df <- df[seq_len(as.integer(limit)), , drop = FALSE]
  results <- vector("list", nrow(df))

  for (index in seq_len(nrow(df))) {
    row <- df[index, , drop = FALSE]
    pmid <- as.character(row$pmid[[1L]])
    entry_id <- paste0("pmid_", pmid)
    prog((index - 1) / max(1, nrow(df)),
         sprintf("Processing PMID %s (%d/%d)", pmid, index, nrow(df)), index, nrow(df))
    article_result <- tryCatch(.library_process_article(
      row, cfg, resume, adjudicate, overwrite, log, article_prog
    ), error = identity)
    if (inherits(article_result, "error")) {
      log(sprintf("PMID %s failed: %s", pmid, conditionMessage(article_result)), "ERROR")
      article_prog(1, sprintf("PMID %s failed: %s", pmid, conditionMessage(article_result)),
                   8L, pmid = pmid, stage = "failed", status = "error")
      results[[index]] <- list(pmid = pmid, status = "failed", error = conditionMessage(article_result), skipped = FALSE)
      if (!isTRUE(continue_on_error)) stop(article_result)
    } else results[[index]] <- article_result
    prog(index / max(1, nrow(df)), sprintf("Completed %d/%d articles", index, nrow(df)),
         index, nrow(df))
  }
  prog(1, "Literature processing complete", nrow(df), nrow(df))
  statuses <- vapply(results, function(x) as.character(x$status %||% "unknown")[[1L]], character(1))
  list(
    results = results,
    summary = list(
      selected = nrow(df),
      tiers = tiers,
      status_counts = as.list(table(statuses)),
      catalog_dir = cfg$catalog_dir,
      providers = lapply(.library_llm_roles(), function(role) {
        endpoint <- .library_llm_role(cfg, role)
        endpoint[c("provider", "model")]
      }) |> stats::setNames(.library_llm_roles())
    )
  )
}
