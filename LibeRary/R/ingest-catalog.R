#' Publish an extracted model to the catalogue
#' @param metadata Publication metadata.
#' @param extraction Extraction list.
#' @param cfg Ingest configuration.
#' @param status Initial workflow status.
#' @param raw_llm Optional immutable LLM audit object.
#' @param library_id Optional stable entry id.
#' @param assessment Optional independent evidence assessment.
#' @param overwrite Update an existing entry and archive its previous version.
#' @param document_bundle Optional canonical document-bundle manifest.
#' @return Published paths and mapping details.
#' @export
ingest_publish_catalog_entry <- function(metadata, extraction, cfg = NULL, status = "stub",
                                         raw_llm = NULL, library_id = NULL,
                                         assessment = NULL, overwrite = TRUE,
                                         document_bundle = NULL) {
  cfg <- if (is.null(cfg)) ingest_load_config() else ingest_validate_config(cfg)
  # Defend the catalogue boundary as well as the LLM parser. This also repairs
  # callers supplying a previously cached extraction containing percentages.
  extraction <- .library_normalize_llm_probabilities(extraction, "extraction")
  extraction <- library_model_enrich(extraction)
  if (!is.null(assessment)) {
    assessment <- .library_normalize_llm_probabilities(assessment, "assessment")
  }
  ingest_ensure_dirs(cfg); .library_initialize_catalog(cfg$catalog_dir)
  meta <- ingest_coalesce_metadata(metadata)
  fallback <- substr(.library_text_fingerprint(paste(meta$title, meta$doi)), 1L, 12L)
  library_id <- .library_valid_id(library_id %||% paste0("pmid_", if (nzchar(meta$pmid)) meta$pmid else fallback))
  if (!status %in% LIBRARY_STATUS_LEVELS) stop("Unknown catalogue status: ", status)
  if (status %in% c("validated", "mbma_source")) {
    stop(
      "Automated publication cannot create a `", status,
      "` catalogue entry. Publish to draft/review first, then use `library_review()` ",
      "after the qualification gate has passed.", call. = FALSE
    )
  }
  .library_catalog_repository(cfg$catalog_dir)$revise(
    library_id, status, overwrite, function(entry_dir, old_manifest, version) {
    # Never mix extraction or assessment artefacts from different versions.
    unlink(file.path(entry_dir, "extraction"), recursive = TRUE, force = TRUE)
    dir.create(file.path(entry_dir, "extraction"), recursive = TRUE, showWarnings = FALSE)
    ctl <- ingest_map_to_ctl(extraction, metadata = meta)
    mapping <- attr(ctl, "mapping")
    .library_atomic_write_lines(ctl, file.path(entry_dir, "model.ctl"))
    .library_atomic_write_lines(.library_bibtex(metadata, library_id), file.path(entry_dir, "references.bib"))
    if (!is.null(raw_llm)) .library_atomic_write(raw_llm, file.path(entry_dir, "extraction", "raw_llm.json"))
    evidence_ledger_source <- as.character(
      raw_llm$text$evidence_ledger_path %||% raw_llm$evidence_ledger_path %||% ""
    )[[1L]]
    evidence_ledger_artifact <- NULL
    if (nzchar(evidence_ledger_source) && file.exists(evidence_ledger_source)) {
      evidence_ledger_target <- file.path(entry_dir, "extraction", "evidence-ledger.json")
      if (!file.copy(evidence_ledger_source, evidence_ledger_target, overwrite = TRUE)) {
        stop("Unable to preserve the evidence ledger for ", library_id, ".")
      }
      evidence_ledger_artifact <- "extraction/evidence-ledger.json"
    }
    .library_atomic_write(extraction, file.path(entry_dir, "extraction", "parsed.json"))
    if (!is.null(assessment)) .library_atomic_write(assessment, file.path(entry_dir, "extraction", "assessment.json"))
    reproduction <- list(enabled = FALSE, eligible = FALSE, scorable = FALSE,
                         status = "not_planned", blockers = character())
    if (isTRUE(cfg$reproduction$enabled)) {
      reproduction_dir <- file.path(entry_dir, "reproduction")
      unlink(reproduction_dir, recursive = TRUE, force = TRUE)
      dir.create(reproduction_dir, recursive = TRUE, showWarnings = FALSE)
      plan <- tryCatch(library_reproduction_plan(
          extraction,
          allow_generated_defaults = cfg$reproduction$allow_generated_defaults
        ), error = identity)
      if (inherits(plan, "error")) {
        reproduction <- list(enabled = TRUE, eligible = FALSE, scorable = FALSE,
                             status = "failed", blockers = "reproduction_planning_failed",
                             error = conditionMessage(plan), error_artifact = "reproduction/error.json")
        .library_atomic_write(list(
          status = "failed", stage = "planning", error = conditionMessage(plan),
          created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
        ), file.path(reproduction_dir, "error.json"))
      } else {
        plan_audit <- plan
        plan_audit$source_extraction <- NULL
        .library_atomic_write(plan_audit, file.path(reproduction_dir, "plan.json"))
        reproduction <- list(
          enabled = TRUE, eligible = isTRUE(plan$eligible), scorable = isTRUE(plan$scorable),
          status = if (isTRUE(plan$eligible)) "planned" else "blocked",
          blockers = plan$blockers, assumptions = plan$assumptions,
          plan_artifact = "reproduction/plan.json"
        )
        if (isTRUE(cfg$reproduction$auto_run) && isTRUE(plan$eligible)) {
          run <- tryCatch(library_reproduction_run(
            plan, output_dir = reproduction_dir, nsim = cfg$reproduction$nsim,
            seed = cfg$reproduction$seed, n_cores = cfg$reproduction$n_cores,
            allow_generated_defaults = cfg$reproduction$allow_generated_defaults
          ), error = identity)
          if (inherits(run, "error")) {
            reproduction$status <- "failed"
            reproduction$error <- conditionMessage(run)
          } else {
            reproduction$status <- run$status
            reproduction$score <- run$score$summary
            reproduction$result_artifact <- "reproduction/reproduction.json"
            reproduction$figure_artifact <- "reproduction/reproduction.png"
          }
        }
      }
    }
    now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
    manifest <- list(
      schema_version = LIBRARY_SCHEMA_VERSION, library_id = library_id, version = version,
      status = status, title = extraction$title %||% meta$title, created_at = old_manifest$created_at %||% now,
      updated_at = now,
      model = list(artifact = "model.ctl", advan = mapping$advan, trans = mapping$trans,
                   type = extraction$model_type %||% "unknown", use_ode = mapping$advan %in% c(6L, 13L),
                   canonical = extraction$structural_model$canonical,
                   implementations = extraction$structural_model$implementations,
                   generated_suggestion = TRUE, generated_defaults = mapping$generated_defaults,
                   eta_distributions = mapping$eta_distributions,
                   omega_conversions = mapping$omega_conversions,
                   sigma_conversions = mapping$sigma_conversions,
                   covariance_conversions = mapping$covariance_conversions,
                   validation_error = mapping$validation_error),
      study = list(compound = extraction$compound %||% "", population = extraction$population %||% "",
                   route = extraction$route %||% "", n_subjects = extraction$n_subjects %||% NULL,
                   population_details = extraction$population_details,
                   dosing = extraction$dosing,
                   keywords = ingest_score_model_relevance(paste(meta$title, meta$abstract))$keywords,
                   abstract = meta$abstract, dataset_fingerprint = paste0("pmid:", meta$pmid)),
      confidence = extraction$confidence %||% list(overall = 0, fields = list()),
      provenance = list(source_type = if (status == "stub") "literature_stub" else "literature",
                        pmid = meta$pmid, doi = meta$doi, journal = meta$journal, year = meta$year,
                        authors = metadata$authors %||% character(), software = extraction$software %||% NULL,
                        estimation_method = extraction$estimation_method %||% NULL,
                        source_text_stored = FALSE, llm_audit = !is.null(raw_llm),
                        extraction_pipeline = raw_llm$text$pipeline %||% NULL,
                        extraction_pipeline_version = raw_llm$text$pipeline_version %||% NULL,
                        evidence_ledger = evidence_ledger_artifact,
                        source_document_sha256 = document_bundle$source$sha256 %||% NULL,
                        document_parser = document_bundle$parser$name %||% NULL,
                        document_bundle = document_bundle$manifest_path %||% NULL),
      qualification = list(author_validated = FALSE, human_reviewed = FALSE,
                           automated_assessment = assessment %||% list(status = "not_run"),
                           mapping_review_required = mapping$review_required,
                           reproduction = reproduction, simulation_checks = list(reproduction),
                           clinical_use = list()),
      relations = old_manifest$relations %||% list(same_compound = character(), prior_version = character(), mbma_pool = FALSE)
    )
    if (!is.null(document_bundle$article_decision_sha256)) {
      manifest$provenance$publication_receipt <- .library_article_receipt(
        library_id, version, document_bundle$article_decision_sha256,
        file.path(entry_dir, "model.ctl")
      )
    }
    checks <- library_validate(manifest = manifest, root = cfg$catalog_dir, check_artifact = FALSE)
    if (!checks$valid) stop(paste(checks$errors, collapse = "; "))
    .library_atomic_write(manifest, file.path(entry_dir, "manifest.json"))
    list(mapping = mapping, reproduction = reproduction)
  })
}

#' Rebuild the catalogue index (compatibility helper)
#' @keywords internal
ingest_update_catalog_index <- function(catalog_dir, library_id = NULL, title = NULL, status = NULL) {
  .library_initialize_catalog(catalog_dir)
  .library_rebuild_index(catalog_dir)
  invisible(file.path(catalog_dir, "index.json"))
}

#' Batch extract, assess and publish discovered publications
#' @param manifest Discover manifest path or data frame.
#' @param cfg Ingest configuration.
#' @param limit Maximum records.
#' @param use_ollama Legacy switch; `FALSE` creates metadata stubs.
#' @param assess Run the independently configured assessment role.
#' @param resume Skip PMIDs already present in the target catalogue.
#' @param overwrite Update existing entries when `resume=FALSE`.
#' @param log Optional logger.
#' @param progress Optional progress callback.
#' @return Batch results and provider summary.
#' @export
ingest_extract_batch <- function(manifest, cfg = NULL, limit = 10L, use_ollama = TRUE,
                                 assess = TRUE, resume = TRUE, overwrite = TRUE,
                                 log = NULL, progress = NULL) {
  log <- log %||% function(...) invisible(NULL)
  prog <- function(value, message, step = NA_integer_, total = NA_integer_) if (!is.null(progress)) progress(value, message, step, total)
  cfg <- if (is.character(cfg) && length(cfg) == 1L) ingest_load_config(cfg) else if (is.null(cfg)) ingest_load_config() else ingest_validate_config(cfg)
  if (!isTRUE(use_ollama)) cfg$llm$indexing$provider <- "none"
  ingest_ensure_dirs(cfg); .library_initialize_catalog(cfg$catalog_dir)
  df <- if (is.character(manifest) && length(manifest) == 1L && file.exists(manifest)) ingest_read_manifest(manifest) else if (is.data.frame(manifest)) manifest else stop("`manifest` must be a CSV path or data frame.")
  df <- df[df$acquisition_class != "skipped", , drop = FALSE]
  if (nrow(df) > limit) df <- df[seq_len(limit), , drop = FALSE]
  existing <- tryCatch(library_list(root = cfg$catalog_dir)$library_id, error = function(e) character())
  results <- vector("list", nrow(df))
  for (i in seq_len(nrow(df))) {
    pmid <- as.character(df$pmid[[i]])
    entry_id <- paste0("pmid_", pmid)
    if (isTRUE(resume) && entry_id %in% existing) {
      log(sprintf("Skipping PMID %s (already indexed)", pmid), "INFO")
      results[[i]] <- list(pmid = pmid, library_id = entry_id, skipped = TRUE)
      next
    }
    prog((i - 1) / max(1, nrow(df)), sprintf("Indexing PMID %s (%d/%d)", pmid, i, nrow(df)), i, nrow(df))
    metadata <- ingest_entrez_fetch_metadata(pmid, cfg = cfg, use_cache = TRUE)[[pmid]]
    if (is.null(metadata)) metadata <- list(pmid = pmid, title = df$title[[i]] %||% "", abstract = "",
      doi = df$doi[[i]] %||% "", journal = df$publisher[[i]] %||% "", year = df$year[[i]] %||% "", pmcid = df$pmcid[[i]] %||% "", authors = character())
    pdf <- file.path(cfg$inbox_dir, pmid, "article.pdf")
    ex <- ingest_extract_model(metadata, cfg, if (file.exists(pdf)) pdf else NULL, assess = assess)
    pub <- ingest_publish_catalog_entry(metadata, ex$extraction, cfg, ex$status, ex$raw_llm,
                                        entry_id, assessment = ex$assessment, overwrite = overwrite)
    results[[i]] <- c(pub, list(pmid = pmid, used_full_text = ex$used_full_text, skipped = FALSE))
    log(sprintf("Published %s (%s)", pub$library_id, ex$status), "INFO")
  }
  prog(1, "Indexing complete", nrow(df), nrow(df))
  list(results = results, summary = list(processed = sum(!vapply(results, function(x) isTRUE(x$skipped), logical(1))),
    skipped = sum(vapply(results, function(x) isTRUE(x$skipped), logical(1))), catalog_dir = cfg$catalog_dir,
    indexing = .library_llm_role(cfg, "indexing")[c("provider", "model")],
    assessment = .library_llm_role(cfg, "assessment")[c("provider", "model")]))
}
