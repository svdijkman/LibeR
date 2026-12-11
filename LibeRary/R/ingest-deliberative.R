DELIBERATIVE_RECONNAISSANCE_PROMPT <- paste(
  "You are the reconnaissance investigator for a pharmacometric evidence review.",
  "Do not attempt to write the final model. Map the models discussed in the article,",
  "distinguish base, intermediate, final, validation, and externally inherited models,",
  "record only source-supported anchor facts, and formulate targeted questions for",
  "later investigators. Treat early structural interpretations as hypotheses rather",
  "than facts. Every reported claim needs an exact chunk, page, table, figure, section,",
  "or equation locator and a short evidence excerpt. Return compact JSON only."
)

DELIBERATIVE_INVESTIGATION_PROMPT <- paste(
  "You are one specialist in a staged pharmacometric fact-finding investigation.",
  "Investigate only the assigned topic. Use the supplied evidence excerpts and current",
  "ledger as leads, not as authority. Distinguish the final model from base, candidate,",
  "validation, and externally inherited models. Never fill a gap with a plausible value.",
  "Record conflicting observations separately. Use canonical dotted field names, exact",
  "Assign every claim one domain: structure, theta, omega, sigma, covariates, population,",
  "dosing, reproduction, or other. Claim ids need only be unique within this response.",
  "source locators, short evidence excerpts, reported units and metrics. A reported claim",
  "must be directly visible in the excerpts; derived and inferred claims must name their",
  "dependencies. Return compact JSON only."
)

DELIBERATIVE_REVIEW_PROMPT <- paste(
  "You are the skeptical reviewer in a pharmacometric evidence investigation.",
  "Try to falsify important ledger claims rather than endorsing a coherent-looking model.",
  "Look especially for base-versus-final model confusion, values inherited from another",
  "publication, fixed versus estimated parameters, uncertainty mistaken for variability,",
  "OMEGA/SIGMA scale errors, ETA distribution errors, and conflicting cohort definitions.",
  "Mark an existing question id resolved only when the evidence ledger or supplied source",
  "actually answers it. If evidence is insufficient, return a precise follow-up search",
  "question. Return JSON only."
)

DELIBERATIVE_SYNTHESIS_PROMPT <- paste(
  "You synthesize a final pharmacometric record from an audited evidence ledger.",
  "Use only claims present in the ledger. Prefer directly reported final-model evidence,",
  "then deterministic derivations, and only then explicitly labelled inferences. Never",
  "copy a base-model, validation, bootstrap, or external-model value into the final model.",
  "When a major conflict remains unresolved, use null or [] and describe the limitation.",
  "OMEGA and SIGMA value fields must contain NONMEM variances while reported_value and",
  "reported_metric retain the publication scale. Complete every schema field compactly.",
  "Never turn narrative findings into demographic descriptors or duplicate the same fact.",
  "Use at most 20 short field_evidence records for the most material final-model fields,",
  "and include one or more exact evidence-ledger claim_ids in every field_evidence record.",
  "at most 12 cohorts, and at most 30 distinct descriptors across the entire population."
)

.library_deliberative_instruction <- function(cfg, role, stage_prompt, synthesis = FALSE) {
  override <- trimws(as.character(cfg$llm[[role]]$instruction %||% "")[[1L]])
  # The historical role defaults request the final one-shot schema and conflict
  # with reconnaissance or falsification. Use them only for final synthesis;
  # explicit user instructions remain active for every stage assigned to a role.
  base <- if (nzchar(override)) override else if (isTRUE(synthesis)) {
    .library_role_instruction(cfg, role)
  } else ""
  paste(Filter(nzchar, c(base, stage_prompt)), collapse = "\n\n")
}

.library_evidence_claim_schema <- function(max_items = NULL) {
  item <- list(
    type = "object", additionalProperties = FALSE,
    properties = list(
      id = list(type = "string"),
      domain = list(type = "string", enum = c(
        "structure", "theta", "omega", "sigma", "covariates",
        "population", "dosing", "reproduction", "other"
      )),
      field = list(type = "string"),
      value = list(type = c("string", "null")),
      unit = list(type = c("string", "null")),
      status = list(type = "string", enum = c("reported", "derived", "inferred", "unresolved")),
      model_stage = list(type = "string", enum = c(
        "base", "intermediate", "final", "validation", "bootstrap", "external", "unknown"
      )),
      source_locator = list(type = "string"),
      evidence = list(type = "string"),
      confidence = list(type = "number", minimum = 0, maximum = 1),
      dependencies = list(type = "array", items = list(type = "string")),
      alternatives = list(type = "array", items = list(type = "string"))
    ),
    required = c("id", "domain", "field", "value", "unit", "status", "model_stage",
                 "source_locator", "evidence", "confidence", "dependencies", "alternatives")
  )
  out <- list(type = "array", items = item)
  if (!is.null(max_items)) out$maxItems <- as.integer(max_items)
  out
}

.library_investigation_question_schema <- function() list(
  type = "object", additionalProperties = FALSE,
  properties = list(
    id = list(type = "string"), field = list(type = "string"),
    question = list(type = "string"),
    priority = list(type = "string", enum = c("low", "medium", "high", "critical")),
    search_terms = list(type = "array", items = list(type = "string"))
  ), required = c("id", "field", "question", "priority", "search_terms")
)

.library_reconnaissance_schema <- function() list(
  type = "object", additionalProperties = FALSE,
  properties = list(
    model_present = list(type = "boolean"),
    model_probability = list(type = "number", minimum = 0, maximum = 1),
    model_inventory = list(type = "array", maxItems = 20L, items = list(
      type = "object", additionalProperties = FALSE,
      properties = list(
        id = list(type = "string"), label = list(type = "string"),
        role = list(type = "string", enum = c(
          "base", "intermediate", "final", "validation", "external", "unknown"
        )),
        compound = list(type = c("string", "null")),
        endpoint = list(type = c("string", "null")),
        source_locator = list(type = "string"), evidence = list(type = "string"),
        confidence = list(type = "number", minimum = 0, maximum = 1)
      ), required = c("id", "label", "role", "compound", "endpoint",
                      "source_locator", "evidence", "confidence")
    )),
    anchor_claims = .library_evidence_claim_schema(40L),
    hypotheses = list(type = "array", maxItems = 20L, items = list(
      type = "object", additionalProperties = FALSE,
      properties = list(
        id = list(type = "string"), description = list(type = "string"),
        status = list(type = "string", enum = c("candidate", "supported", "rejected", "unresolved")),
        confidence = list(type = "number", minimum = 0, maximum = 1),
        supporting_claim_ids = list(type = "array", items = list(type = "string")),
        contradicting_claim_ids = list(type = "array", items = list(type = "string"))
      ), required = c("id", "description", "status", "confidence",
                      "supporting_claim_ids", "contradicting_claim_ids")
    )),
    investigation_questions = list(type = "array", maxItems = 30L,
                                   items = .library_investigation_question_schema()),
    relevant_sections = list(type = "array", maxItems = 30L, items = list(
      type = "object", additionalProperties = FALSE,
      properties = list(topic = list(type = "string"), source_locator = list(type = "string"),
                        reason = list(type = "string")),
      required = c("topic", "source_locator", "reason")
    )),
    referenced_sources = list(type = "array", maxItems = 20L, items = list(
      type = "object", additionalProperties = FALSE,
      properties = list(
        kind = list(type = "string"), citation = list(type = "string"),
        reason = list(type = "string"), required_for_reconstruction = list(type = "boolean")
      ), required = c("kind", "citation", "reason", "required_for_reconstruction")
    ))
  ),
  required = c("model_present", "model_probability", "model_inventory", "anchor_claims",
               "hypotheses", "investigation_questions", "relevant_sections", "referenced_sources")
)

.library_investigation_schema <- function() list(
  type = "object", additionalProperties = FALSE,
  properties = list(
    topic = list(type = "string"),
    claims = .library_evidence_claim_schema(60L),
    resolved_question_ids = list(type = "array", items = list(type = "string")),
    new_questions = list(type = "array", maxItems = 20L,
                         items = .library_investigation_question_schema()),
    contradictions = list(type = "array", maxItems = 20L, items = list(
      type = "object", additionalProperties = FALSE,
      properties = list(
        claim_id = list(type = c("string", "null")), description = list(type = "string"),
        source_locator = list(type = "string"), evidence = list(type = "string"),
        severity = list(type = "string", enum = c("minor", "major"))
      ), required = c("claim_id", "description", "source_locator", "evidence", "severity")
    )),
    coverage = list(type = "number", minimum = 0, maximum = 1),
    summary = list(type = "string")
  ), required = c("topic", "claims", "resolved_question_ids", "new_questions",
                  "contradictions", "coverage", "summary")
)

.library_falsification_schema <- function() list(
  type = "object", additionalProperties = FALSE,
  properties = list(
    verdicts = list(type = "array", maxItems = 100L, items = list(
      type = "object", additionalProperties = FALSE,
      properties = list(
        claim_id = list(type = "string"),
        verdict = list(type = "string", enum = c("supported", "contradicted", "uncertain")),
        corrected_value = list(type = c("string", "null")),
        source_locator = list(type = "string"), evidence = list(type = "string"),
        reason = list(type = "string")
      ), required = c("claim_id", "verdict", "corrected_value", "source_locator", "evidence", "reason")
    )),
    missing_critical = list(type = "array", maxItems = 30L,
                            items = .library_investigation_question_schema()),
    follow_up_queries = list(type = "array", maxItems = 30L,
                             items = .library_investigation_question_schema()),
    resolved_question_ids = list(type = "array", maxItems = 100L,
                                 items = list(type = "string")),
    overall_ready = list(type = "boolean"),
    summary = list(type = "string")
  ), required = c("verdicts", "missing_critical", "follow_up_queries",
                  "resolved_question_ids", "overall_ready", "summary")
)

.library_deliberative_text <- function(bundle, cfg) {
  path <- as.character(bundle$parser$markdown_path %||% "")[[1L]]
  if (!nzchar(path) || !file.exists(path)) return("")
  text <- .library_read_text_utf8(path)
  # Deliberative retrieval sends only selected chunks to each LLM stage, so it
  # can search substantially more of the source than the legacy one-shot lane.
  limit <- suppressWarnings(as.integer(cfg$deliberative$max_document_chars %||% 500000L))
  if (is.finite(limit) && limit > 0L && nchar(text) > limit) {
    text <- substr(text, 1L, limit)
  }
  text
}

.library_document_chunks <- function(text, chunk_chars = 4200L, overlap = 350L) {
  text <- .library_normalize_utf8(as.character(text %||% ""))[[1L]]
  text <- gsub("\r\n?", "\n", text)
  if (!nzchar(trimws(text))) return(list())
  chunk_chars <- max(500L, as.integer(chunk_chars))
  overlap <- max(0L, min(as.integer(overlap), chunk_chars %/% 3L))
  starts <- seq.int(1L, nchar(text), by = max(1L, chunk_chars - overlap))
  chunks <- vector("list", length(starts))
  heading_pattern <- "(?m)^#{1,6}[[:space:]]+.*$"
  page_pattern <- "(?im)^(?:#{1,6}[[:space:]]*)?[[]?page[[:space:]]+[0-9]+[]]?[[:space:]]*$"
  for (index in seq_along(starts)) {
    start <- starts[[index]]
    end <- min(nchar(text), start + chunk_chars - 1L)
    excerpt <- .library_normalize_utf8(substr(text, start, end))[[1L]]
    prefix <- .library_normalize_utf8(
      substr(text, max(1L, start - 12000L), start)
    )[[1L]]
    headings <- regmatches(prefix, gregexpr(heading_pattern, prefix, perl = TRUE))[[1L]]
    pages <- regmatches(prefix, gregexpr(page_pattern, prefix, perl = TRUE))[[1L]]
    heading <- if (length(headings) && !identical(headings[[1L]], "")) utils::tail(headings, 1L) else ""
    page <- if (length(pages) && !identical(pages[[1L]], "")) utils::tail(pages, 1L) else ""
    locator <- paste(Filter(nzchar, c(page, sub("^#+[[:space:]]*", "", heading),
                                      sprintf("characters %d-%d", start, end))), collapse = "; ")
    chunks[[index]] <- list(
      id = sprintf("C%03d", index), locator = locator,
      start = start, end = end, text = excerpt
    )
    if (end >= nchar(text)) {
      chunks <- chunks[seq_len(index)]
      break
    }
  }
  chunks
}

.library_keyword_count <- function(text, keyword) {
  # Boundaries prevent short pharmacometric terms such as ETA from matching
  # ordinary words such as "detail" or "metadata".
  pattern <- paste0(
    "(?<![[:alnum:]_])\\Q", tolower(as.character(keyword)), "\\E(?![[:alnum:]_])"
  )
  text <- .library_normalize_utf8(text)[[1L]]
  # PCRE performs Unicode-aware case folding directly. Avoid base::tolower()
  # on a complete article chunk: the Windows implementation can reject valid
  # UTF-8 containing characters outside the active system locale.
  hits <- gregexpr(pattern, text, perl = TRUE, ignore.case = TRUE)[[1L]]
  if (length(hits) == 1L && hits[[1L]] < 0L) 0L else length(hits)
}

.library_retrieve_chunks <- function(chunks, keywords, limit = 8L) {
  if (!length(chunks)) return(list())
  keywords <- unique(tolower(trimws(as.character(unlist(keywords %||% character())))))
  keywords <- keywords[nzchar(keywords)]
  scores <- vapply(chunks, function(chunk) {
    sum(vapply(keywords, function(keyword) .library_keyword_count(chunk$text, keyword), integer(1)))
  }, numeric(1))
  # The beginning normally contains study identity and population anchors.
  scores[[1L]] <- scores[[1L]] + 0.25
  order_index <- order(scores, decreasing = TRUE, seq_along(scores))
  take <- utils::head(order_index, min(as.integer(limit), length(order_index)))
  chunks[sort(take)]
}

.library_format_chunks <- function(chunks) {
  paste(vapply(chunks, function(chunk) paste0(
    "=== ", chunk$id, " | ", chunk$locator, " ===\n", chunk$text
  ), character(1)), collapse = "\n\n")
}

.library_deliberative_topics <- function() list(
  structure = list(
    keywords = c("structural model", "compartment", "clearance", "volume", "absorption",
                 "elimination", "equation", "advan", "trans", "final model", "base model"),
    instruction = paste(
      "Establish model inventory and final-model structure: route, compartments, input,",
      "elimination, parameterization, equations, delays and nonlinearities. Record ADVAN/TRANS",
      "as reported only; otherwise create an explicitly inferred hypothesis with alternatives."
    )
  ),
  theta_covariates = list(
    keywords = c("parameter estimate", "typical value", "theta", "fixed", "covariate",
                 "allometric", "centred", "centered", "bootstrap", "relative standard error"),
    instruction = paste(
      "Find final-model THETAs and covariate equations. Preserve names, values, units, fixed",
      "status, uncertainty, centering and exponents. Separate base, final, validation and",
      "bootstrap columns. Use fields such as parameters.theta.CL.typical and covariates.WT.CL."
    )
  ),
  omega_iov = list(
    keywords = c("omega", "interindividual", "between-subject", "variability", "eta",
                 "interoccasion", "iov", "covariance", "correlation", "shrinkage"),
    instruction = paste(
      "Find ETA-to-parameter assignments, normal versus exponential equations, IIV/IOV,",
      "OMEGA variances, SDs, CVs and covariance blocks. Keep reported metric separate from",
      "converted variance. Do not treat shrinkage, RSE or bootstrap precision as OMEGA."
    )
  ),
  sigma_observation = list(
    keywords = c("sigma", "residual error", "proportional error", "additive error",
                 "combined error", "observation model", "blq", "likelihood", "residual variability"),
    instruction = paste(
      "Find the observation and residual-error model for every endpoint, including scale,",
      "additive/proportional components, reported metric, BLQ handling and transformations.",
      "Use an explicit .none claim if the article states that a component was absent."
    )
  ),
  population_dosing = list(
    keywords = c("patients", "subjects", "demographic", "age", "weight", "sex", "cyp",
                 "genotype", "phenotype", "dose", "dosing", "infusion", "administration"),
    instruction = paste(
      "Find each cohort, its role and sample count, demographics with reported summary form,",
      "organ function and CYP records, plus dose regimens, routes, intervals and infusion",
      "durations. Do not merge development and validation populations."
    )
  ),
  reproduction_data = list(
    keywords = c("figure", "table", "concentration", "time", "observed", "prediction",
                 "visual predictive", "goodness-of-fit", "simulation", "external validation"),
    instruction = paste(
      "Inventory tables and figures that can test the reconstructed model. Record digitizable",
      "concentration-time or distribution data, axes, units, statistic, uncertainty and cohort.",
      "Do not invent points that cannot be read reliably."
    )
  )
)

.library_messages_text <- function(messages) {
  pieces <- character()
  for (message in messages) {
    content <- message$content %||% ""
    if (is.list(content)) {
      content <- vapply(content, function(block) {
        if (identical(block$type %||% "", "text")) as.character(block$text %||% "") else "[image]"
      }, character(1))
    }
    pieces <- c(pieces, paste(content, collapse = "\n"))
  }
  paste(pieces, collapse = "\n\n")
}

.library_stage_audit_summary <- function(audit) list(
  stage = audit$stage %||% "", role = audit$role %||% "",
  provider = audit$provider %||% "", model = audit$model %||% "",
  elapsed_seconds = audit$elapsed_seconds %||% NULL,
  runtime = audit$runtime %||% NULL, retry_count = audit$retry_count %||% 0L,
  cached = isTRUE(audit$cached), cache_path = audit$cache_path %||% ""
)

#' Run a staged evidence-led model investigation
#'
#' The article is mapped into searchable chunks, investigated by pharmacometric
#' topic, challenged by a skeptical reviewer, optionally re-searched for gaps,
#' checked deterministically, and only then synthesized into the standard
#' LibeRary extraction schema. Every stage is content-addressed and resumable.
#'
#' @param metadata Publication metadata.
#' @param bundle Document bundle or bundle path.
#' @param cfg LibeRary configuration.
#' @param progress Optional callback accepting `value`, `message`, and `stage`.
#' @param force Ignore reusable stage caches.
#' @param chat Chat function, primarily for deterministic testing.
#' @return A text-lane-compatible result with an evidence-led audit.
#' @export
ingest_deliberative_extract <- function(metadata, bundle, cfg = NULL, progress = NULL,
                                        force = FALSE, chat = library_llm_chat) {
  cfg <- if (is.null(cfg)) ingest_load_config() else ingest_validate_config(cfg)
  if (is.character(bundle) && length(bundle) == 1L) bundle <- ingest_read_document_bundle(bundle)
  meta <- ingest_coalesce_metadata(metadata)
  report <- function(value, message, stage) {
    if (!is.null(progress)) progress(value, message, stage)
  }
  text <- .library_deliberative_text(bundle, cfg)
  if (!nzchar(text)) return(list(
    available = FALSE, lane = "text", error = "Parsed document text is unavailable."
  ))
  report(0.02, "Building searchable document evidence map (CPU)", "document_map")
  chunks <- .library_document_chunks(
    text, cfg$deliberative$chunk_chars, cfg$deliberative$chunk_overlap
  )
  topics <- .library_deliberative_topics()
  cache <- isTRUE(cfg$deliberative$cache_stages)
  stage_audits <- list()
  visual_review <- NULL
  run_stage <- function(name, messages, schema, role, value, message, stage_cfg = NULL) {
    report(value, message, name)
    output <- .library_investigation_stage(
      name, messages, schema, stage_cfg %||% cfg, role, bundle, cache = cache,
      force = force, chat = chat
    )
    stage_audits[[name]] <<- output$audit
    output
  }

  recon_terms <- unique(unlist(lapply(topics, `[[`, "keywords")))
  recon_chunks <- .library_retrieve_chunks(
    chunks, recon_terms, max(cfg$deliberative$max_chunks_per_stage, 10L)
  )
  recon_user <- paste0(
    "PMID: ", meta$pmid, "\nTITLE: ", meta$title, "\nDOI: ", meta$doi,
    "\n\nCreate the document map and investigation agenda from these retrieved excerpts. ",
    "A missing fact is a question, not permission to infer it.\n\n",
    .library_format_chunks(recon_chunks)
  )
  recon <- run_stage(
    "reconnaissance",
    list(list(role = "system", content = .library_deliberative_instruction(
      cfg, "indexing", DELIBERATIVE_RECONNAISSANCE_PROMPT
    )), list(role = "user", content = recon_user)),
    .library_reconnaissance_schema(), "indexing", 0.06,
    "Reconnaissance: model inventory and investigation agenda (LLM)"
  )
  ledger <- .library_new_evidence_ledger(meta, bundle, recon$value)
  ledger <- .library_ledger_add_claims(ledger, recon$value$anchor_claims, "reconnaissance")
  ledger <- .library_ledger_add_questions(
    ledger, recon$value$investigation_questions, "reconnaissance"
  )
  ledger$stage_summaries$reconnaissance <- list(
    model_count = length(recon$value$model_inventory %||% list()),
    anchor_claim_count = length(recon$value$anchor_claims %||% list())
  )

  topic_names <- names(topics)
  topic_progress <- seq(0.16, 0.60, length.out = length(topic_names))
  for (index in seq_along(topic_names)) {
    topic <- topic_names[[index]]
    specification <- topics[[topic]]
    open_terms <- unlist(lapply(ledger$questions %||% list(), function(question) {
      if (grepl(topic, question$field %||% "", fixed = TRUE) ||
          any(vapply(specification$keywords, function(term) grepl(term, question$question %||% "",
                                                               ignore.case = TRUE), logical(1)))) {
        c(question$field, question$question, question$search_terms)
      } else character()
    }))
    evidence <- .library_retrieve_chunks(
      chunks, c(specification$keywords, open_terms), cfg$deliberative$max_chunks_per_stage
    )
    user <- paste0(
      "INVESTIGATION TOPIC: ", topic, "\n", specification$instruction,
      "\n\nCURRENT EVIDENCE LEDGER (may contain hypotheses or conflicts):\n",
      .library_compact_ledger(ledger, cfg$deliberative$ledger_context_chars),
      "\n\nRETRIEVED SOURCE EXCERPTS:\n", .library_format_chunks(evidence)
    )
    stage <- run_stage(
      paste0("investigate_", topic),
      list(list(role = "system", content = .library_deliberative_instruction(
        cfg, "indexing", DELIBERATIVE_INVESTIGATION_PROMPT
      )), list(role = "user", content = user)),
      .library_investigation_schema(), "indexing", topic_progress[[index]],
      paste("Fact-finding:", gsub("_", " / ", topic), "(LLM)")
    )
    ledger <- .library_ledger_merge_investigation(ledger, stage$value, topic)
  }

  review_terms <- c("final model", "base model", "fixed", "bootstrap", "validation",
                    "omega", "sigma", "eta", "table", "supplement")
  review_evidence <- .library_retrieve_chunks(
    chunks, c(review_terms, unlist(lapply(ledger$questions, `[[`, "search_terms"))),
    max(cfg$deliberative$max_chunks_per_stage, 10L)
  )
  review_messages <- function(extra = "") list(
    list(role = "system", content = .library_deliberative_instruction(
      cfg, "assessment", DELIBERATIVE_REVIEW_PROMPT
    )),
    list(role = "user", content = paste0(
      "Challenge this evidence ledger against the retrieved source. Do not synthesize the model.",
      if (nzchar(extra)) paste0("\n", extra) else "",
      "\n\nLEDGER:\n", .library_compact_ledger(ledger, cfg$deliberative$ledger_context_chars),
      "\n\nSOURCE EXCERPTS:\n", .library_format_chunks(review_evidence)
    ))
  )
  review <- run_stage(
    "falsification_1", review_messages(), .library_falsification_schema(),
    "assessment", 0.68, "Skeptical falsification review (LLM)"
  )
  ledger <- .library_ledger_apply_review(ledger, review$value, "falsification_1")

  latest_review <- review$value
  rounds <- cfg$deliberative$max_gap_rounds
  if (rounds > 0L) for (round in seq_len(rounds)) {
    review_terms <- .library_review_search_terms(latest_review)
    open_terms <- .library_open_question_search_terms(ledger)
    terms <- unique(c(review_terms, open_terms))
    if ((isTRUE(latest_review$overall_ready) && !length(open_terms)) || !length(terms)) break
    gap_chunks <- .library_retrieve_chunks(
      chunks, c(terms, "supplement", "appendix", "table", "equation"),
      max(cfg$deliberative$max_chunks_per_stage, 10L)
    )
    gap_name <- paste0("gap_search_", round)
    gap_user <- paste0(
      "Resolve the high-priority open ledger questions and any skeptical-review gaps. Search terms: ",
      paste(terms, collapse = "; "),
      "\n\nCURRENT LEDGER:\n",
      .library_compact_ledger(ledger, cfg$deliberative$ledger_context_chars),
      "\n\nTARGETED SOURCE EXCERPTS:\n", .library_format_chunks(gap_chunks)
    )
    gap <- run_stage(
      gap_name,
      list(list(role = "system", content = .library_deliberative_instruction(
        cfg, "indexing", DELIBERATIVE_INVESTIGATION_PROMPT
      )), list(role = "user", content = gap_user)),
      .library_investigation_schema(), "indexing", 0.72 + 0.05 * round,
      paste("Targeted gap search round", round, "(LLM)")
    )
    ledger <- .library_ledger_merge_investigation(ledger, gap$value, gap_name)
    review_name <- paste0("falsification_", round + 1L)
    follow <- run_stage(
      review_name, review_messages("Reassess previously missing and contradicted fields after the gap search."),
      .library_falsification_schema(), "assessment", 0.75 + 0.05 * round,
      paste("Falsification review round", round + 1L, "(LLM)")
    )
    latest_review <- follow$value
    ledger <- .library_ledger_apply_review(ledger, latest_review, review_name)
  }

  paths <- as.character(unlist(bundle$vision$image_paths %||% character()))
  paths <- paths[file.exists(paths)]
  if (isTRUE(cfg$deliberative$visual_verification) && length(paths)) {
    pages <- as.integer(unlist(bundle$vision$page_numbers %||% seq_along(paths)))
    visual_prompt <- paste0(
      "Independently verify the ledger's material structure, parameter, variability, dosing,",
      "and population claims against the original PDF pages. Focus on tables, equations,",
      "captions and footnotes. Return claim verdicts and precise missing-evidence questions.",
      "\n\nLEDGER:\n", .library_compact_ledger(ledger, cfg$deliberative$visual_context_chars)
    )
    visual_cfg <- cfg
    visual_endpoint <- .library_llm_role(visual_cfg, "vision")
    if (identical(visual_endpoint$provider, "ollama")) {
      visual_cfg$llm$vision$num_ctx <- max(
        as.integer(visual_endpoint$num_ctx %||% visual_cfg$ollama$num_ctx),
        cfg$deliberative$visual_num_ctx
      )
      visual_cfg$llm$vision$num_predict <- max(
        as.integer(visual_endpoint$num_predict %||% visual_cfg$ollama$num_predict),
        cfg$deliberative$visual_num_predict
      )
    }
    visual <- run_stage(
      "visual_verification",
      list(list(role = "system", content = .library_deliberative_instruction(
        cfg, "vision", DELIBERATIVE_REVIEW_PROMPT
      )), library_image_message(visual_prompt, paths, paste("Original PDF page", pages), detail = "high")),
      .library_falsification_schema(), "vision", 0.88,
      "Independent table/equation verification from PDF pages (vision LLM)",
      stage_cfg = visual_cfg
    )
    visual_review <- visual
    ledger <- .library_ledger_apply_review(ledger, visual$value, "visual_verification")
  }

  report(0.92, "Running deterministic cross-field consistency checks (CPU)", "consistency_checks")
  checks <- .library_ledger_consistency_checks(ledger)
  ledger$deterministic_checks <- checks
  ledger_dir <- file.path(bundle$bundle_path, "investigation")
  if (!dir.exists(ledger_dir)) dir.create(ledger_dir, recursive = TRUE, showWarnings = FALSE)
  ledger_path <- file.path(ledger_dir, "evidence-ledger.json")
  .library_atomic_write(ledger, ledger_path)

  if (!isTRUE(checks$ready)) {
    limitations <- unique(c(
      as.character(checks$errors %||% character()),
      as.character(checks$warnings %||% character()),
      "Final model synthesis was not run because the deterministic evidence gate failed."
    ))
    review_only <- list(
      model_present = isTRUE(recon$value$model_present),
      model_probability = as.numeric(recon$value$model_probability %||% 0),
      recoverability = list(
        overall = 0, structure = 0, parameters = 0,
        variability = 0, covariates = 0, data = 0
      ),
      extraction = ingest_stub_extraction(
        meta, "deterministic_consistency_gate_failed"
      ),
      field_evidence = list(), limitations = as.list(limitations)
    )
    audit <- list(
      lane = "deliberative_text", pipeline = "evidence_led_deliberative",
      pipeline_version = LIBRARY_PROMPT_VERSION,
      evidence_ledger_path = normalizePath(
        ledger_path, winslash = "/", mustWork = TRUE
      ),
      evidence_claim_count = length(ledger$claims),
      open_question_count = length(ledger$questions),
      deterministic_checks = checks,
      synthesis_skipped = TRUE,
      synthesis_skip_reason = "deterministic_consistency_gate_failed",
      stages = lapply(stage_audits, .library_stage_audit_summary)
    )
    report(
      1, "Evidence investigation requires review; synthesis was not run",
      "deliberative_gate_blocked"
    )
    return(list(
      available = TRUE, lane = "text", result = review_only, audit = audit,
      evidence_ledger = ledger, checks = checks, visual_review = visual_review
    ))
  }

  synthesis_input <- paste0(
    "Create the final lane response for PMID ", meta$pmid, ". The evidence ledger, skeptical",
    "reviews and deterministic checks are the only permitted factual source. Populate the",
    "final model, not base/candidate/validation models. Every field_evidence item must cite",
    "one or more exact claim_ids from the ledger. If coverage or consistency is insufficient,",
    "retain nulls and limitations.",
    "\n\nEVIDENCE LEDGER:\n",
    .library_compact_ledger(ledger, cfg$deliberative$synthesis_context_chars),
    "\n\nDETERMINISTIC CHECKS:\n",
    jsonlite::toJSON(checks, auto_unbox = TRUE, null = "null", digits = NA)
  )
  synthesis_cfg <- cfg
  synthesis_endpoint <- .library_llm_role(synthesis_cfg, "indexing")
  if (identical(synthesis_endpoint$provider, "ollama")) {
    synthesis_cfg$llm$indexing$num_ctx <- max(
      as.integer(synthesis_endpoint$num_ctx %||% synthesis_cfg$ollama$num_ctx),
      cfg$deliberative$synthesis_num_ctx
    )
    synthesis_cfg$llm$indexing$num_predict <- max(
      as.integer(synthesis_endpoint$num_predict %||% synthesis_cfg$ollama$num_predict),
      cfg$deliberative$synthesis_num_predict
    )
  }
  synthesis <- run_stage(
    "synthesis",
    list(list(role = "system", content = .library_deliberative_instruction(
      cfg, "indexing", DELIBERATIVE_SYNTHESIS_PROMPT, synthesis = TRUE
    )), list(role = "user", content = synthesis_input)),
    .library_deliberative_lane_schema(), "indexing", 0.95,
    "Evidence-constrained final model synthesis (LLM)", stage_cfg = synthesis_cfg
  )
  value <- .library_enrich_lane_result(synthesis$value)
  binding_checks <- .library_synthesis_binding_checks(value, ledger)
  retries <- sum(vapply(stage_audits, function(audit) {
    suppressWarnings(as.integer(audit$retry_count %||% 0L))
  }, integer(1)), na.rm = TRUE)
  audit <- synthesis$audit
  audit$lane <- "deliberative_text"
  audit$retry_count <- retries
  audit$pipeline <- "evidence_led_deliberative"
  audit$pipeline_version <- LIBRARY_PROMPT_VERSION
  audit$evidence_ledger_path <- normalizePath(ledger_path, winslash = "/", mustWork = TRUE)
  audit$evidence_claim_count <- length(ledger$claims)
  audit$open_question_count <- length(ledger$questions)
  audit$deterministic_checks <- checks
  audit$synthesis_binding_checks <- binding_checks
  audit$stages <- lapply(stage_audits, .library_stage_audit_summary)
  if (!isTRUE(binding_checks$ready)) {
    audit$synthesis_quarantined <- TRUE
    audit$synthesis_quarantine_reason <- "ledger_binding_gate_failed"
    review_only <- list(
      model_present = isTRUE(recon$value$model_present),
      model_probability = as.numeric(recon$value$model_probability %||% 0),
      recoverability = list(
        overall = 0, structure = 0, parameters = 0,
        variability = 0, covariates = 0, data = 0
      ),
      extraction = ingest_stub_extraction(meta, "ledger_binding_gate_failed"),
      field_evidence = list(),
      limitations = as.list(unique(c(
        as.character(binding_checks$errors),
        "The synthesized extraction was quarantined because its material fields were not bound to active evidence-ledger claims."
      )))
    )
    report(
      1, "Synthesized model requires review; ledger bindings failed",
      "deliberative_binding_gate_blocked"
    )
    return(list(
      available = TRUE, lane = "text", result = review_only, audit = audit,
      evidence_ledger = ledger, checks = checks, visual_review = visual_review
    ))
  }
  report(1, "Deliberative evidence investigation complete", "deliberative_complete")
  list(available = TRUE, lane = "text", result = value, audit = audit,
       evidence_ledger = ledger, checks = checks, visual_review = visual_review)
}
