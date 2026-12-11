# Validated value snapshot of one ingest request. Configuration resolution is
# separate from execution/bootstrap and never writes credentials to progress.
.library_ingest_command <- function(params) {
  cfg <- ingest_load_config(params$config_path)
  if (nzchar(params$entrez_email %||% "")) {
    cfg$entrez$email <- params$entrez_email
    cfg$unpaywall$email <- params$entrez_email
  }
  if (nzchar(params$entrez_api_key %||% "")) {
    cfg$entrez$api_key <- params$entrez_api_key
  }
  if (nzchar(params$data_dir %||% "")) {
    cfg$data_dir <- params$data_dir
    cfg$inbox_dir <- file.path(params$data_dir, "inbox")
    cfg$cache_dir <- file.path(params$data_dir, "cache")
    cfg$catalog_dir <- file.path(params$data_dir, "catalog")
  }
  if (nzchar(params$indexing_provider %||% "")) cfg$llm$indexing$provider <- params$indexing_provider
  if (nzchar(params$indexing_model %||% "")) cfg$llm$indexing$model <- params$indexing_model
  if (nzchar(params$assessment_provider %||% "")) cfg$llm$assessment$provider <- params$assessment_provider
  if (nzchar(params$assessment_model %||% "")) cfg$llm$assessment$model <- params$assessment_model
  for (role in c("triage", "vision", "adjudication")) {
    provider <- params[[paste0(role, "_provider")]] %||% ""
    model <- params[[paste0(role, "_model")]] %||% ""
    if (nzchar(provider)) cfg$llm[[role]]$provider <- provider
    if (nzchar(model)) cfg$llm[[role]]$model <- model
  }
  if (!is.null(params$triage_high_threshold)) cfg$triage$high_threshold <- as.numeric(params$triage_high_threshold)
  if (!is.null(params$triage_intermediate_threshold)) cfg$triage$intermediate_threshold <- as.numeric(params$triage_intermediate_threshold)
  if (!is.null(params$extraction_independence)) {
    cfg$llm$extraction_independence <- as.character(params$extraction_independence)
  } else if (!is.null(params$require_independent_extraction_models)) {
    cfg$llm$extraction_independence <- if (
      isTRUE(params$require_independent_extraction_models)
    ) "required" else "preferred"
  }
  cfg$llm$allow_remote_content <- isTRUE(params$allow_remote_content)
  if (!is.null(params$deliberative_enabled)) {
    cfg$deliberative$enabled <- isTRUE(params$deliberative_enabled)
  }
  if (!is.null(params$deliberative_visual_verification)) {
    cfg$deliberative$visual_verification <- isTRUE(params$deliberative_visual_verification)
  }
  if (!is.null(params$deliberative_vision_lane)) {
    cfg$deliberative$vision_lane <- as.character(params$deliberative_vision_lane)
  }
  if (!is.null(params$deliberative_cache_stages)) {
    cfg$deliberative$cache_stages <- isTRUE(params$deliberative_cache_stages)
  }
  if (!is.null(params$deliberative_max_gap_rounds)) {
    cfg$deliberative$max_gap_rounds <- as.integer(params$deliberative_max_gap_rounds)
  }
  if (!is.null(params$deliberative_max_chunks_per_stage)) {
    cfg$deliberative$max_chunks_per_stage <- as.integer(params$deliberative_max_chunks_per_stage)
  }
  cfg <- ingest_validate_config(cfg)

  structure(list(schema = "liberary.ingest.command", version = 1L,
                 job = params$job, params = params, config = cfg),
            class = "library_ingest_command")
}

.library_ingest_handlers <- function() list(
  discover = ingest_discover, fetch = ingest_fetch_institutional,
  extract = ingest_extract_batch, process = ingest_process_batch,
  count = ingest_entrez_count, latest_manifest = ingest_latest_manifest
)

.library_execute_ingest <- function(command, log, progress, article_progress,
                                    handlers = .library_ingest_handlers()) {
  stopifnot(inherits(command, "library_ingest_command"))
  params <- command$params
  cfg <- command$config
  switch(params$job,
      discover = {
        handlers$discover(
          query = params$query,
          limit = as.integer(params$limit),
          cfg = cfg,
          download_oa = isTRUE(params$download_oa),
          log = log,
          progress = progress
        )
      },
      fetch = {
        manifest <- params$manifest
        if (!nzchar(manifest)) {
          manifest <- handlers$latest_manifest(cfg)
        }
        if (!nzchar(manifest)) stop("No manifest found. Run Discover first.")
        handlers$fetch(
          manifest,
          cfg = cfg,
          classes = params$fetch_classes %||% "needs_institutional",
          tiers = params$tiers %||% c("high", "intermediate"),
          use_chromote_fallback = isTRUE(params$use_chromote_fallback),
          log = log,
          progress = progress
        )
      },
      extract = {
        manifest <- params$manifest
        if (!nzchar(manifest)) {
          manifest <- handlers$latest_manifest(cfg)
        }
        if (!nzchar(manifest)) stop("No manifest found. Run Discover first.")
        handlers$extract(
          manifest,
          cfg = cfg,
          limit = as.integer(params$limit),
          use_ollama = TRUE,
          assess = isTRUE(params$run_assessment),
          resume = isTRUE(params$resume %||% TRUE),
          log = log,
          progress = progress
        )
      },
      process = {
        manifest <- params$manifest
        if (!nzchar(manifest)) manifest <- handlers$latest_manifest(cfg)
        if (!nzchar(manifest)) stop("No manifest found. Run Discover & triage first.")
        handlers$process(
          manifest, cfg = cfg, tiers = params$tiers %||% c("high", "intermediate"),
          limit = as.integer(params$limit), resume = isTRUE(params$resume %||% TRUE),
          adjudicate = isTRUE(params$adjudicate %||% TRUE), log = log, progress = progress,
          article_progress = article_progress
        )
      },
      count = {
        log("Querying PubMed...", "INFO")
        progress(0.05, "Querying PubMed...", 1L, 2L)
        n <- handlers$count(params$query, cfg)
        count_msg <- sprintf("Count: %s hits", format(as.integer(n), big.mark = ",", scientific = FALSE))
        log(sprintf("PubMed count: %s", format(as.integer(n), big.mark = ",", scientific = FALSE)), "INFO")
        progress(1, count_msg, 2L, 2L)
        list(count = n, query = params$query, message = count_msg)
      },
      stop("Unknown job: ", params$job)
  )
}
