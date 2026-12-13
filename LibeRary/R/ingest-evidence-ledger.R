# Pure evidence identity, mutation and synthesis-binding rules.
# No provider, filesystem or GUI dependencies; callers own persistence.
.library_new_evidence_ledger <- function(metadata, bundle, reconnaissance) {
  list(
    schema_version = LIBRARY_SCHEMA_VERSION,
    prompt_version = LIBRARY_PROMPT_VERSION,
    source = list(
      pmid = metadata$pmid %||% "", doi = metadata$doi %||% "",
      title = metadata$title %||% "", sha256 = bundle$source$sha256 %||% ""
    ),
    model_present = reconnaissance$model_present %||% NA,
    model_probability = reconnaissance$model_probability %||% 0,
    model_inventory = reconnaissance$model_inventory %||% list(),
    claims = list(), hypotheses = reconnaissance$hypotheses %||% list(),
    questions = list(),
    contradictions = list(), referenced_sources = reconnaissance$referenced_sources %||% list(),
    stage_summaries = list(), reviews = list()
  )
}

.library_claim_id <- function(claim, stage) {
  supplied <- trimws(as.character(claim$id %||% "")[[1L]])
  if (nzchar(supplied)) {
    prefix <- paste0(stage, "::")
    return(if (startsWith(supplied, prefix)) supplied else paste0(prefix, supplied))
  }
  paste0(stage, "_", substr(digest::digest(list(
    claim$field, claim$value, claim$model_stage, claim$source_locator
  ), algo = "sha256"), 1L, 12L))
}

.library_ledger_add_claims <- function(ledger, claims, stage) {
  claims <- claims %||% list()
  supplied_ids <- vapply(claims, function(claim) {
    trimws(as.character(claim$id %||% "")[[1L]])
  }, character(1))
  namespaced_ids <- vapply(claims, .library_claim_id, character(1), stage = stage)
  id_map <- stats::setNames(namespaced_ids[nzchar(supplied_ids)], supplied_ids[nzchar(supplied_ids)])
  for (claim in claims %||% list()) {
    if (!is.list(claim)) next
    claim$id <- .library_claim_id(claim, stage)
    dependencies <- as.character(unlist(claim$dependencies %||% character()))
    claim$dependencies <- lapply(dependencies, function(id) {
      if (id %in% names(id_map)) unname(id_map[[id]]) else id
    })
    claim$investigation_stage <- stage
    duplicate <- vapply(ledger$claims, function(existing) {
      identical(existing$id %||% "", claim$id) ||
        identical(digest::digest(existing[c("field", "value", "model_stage", "source_locator")]),
                  digest::digest(claim[c("field", "value", "model_stage", "source_locator")]))
    }, logical(1))
    if (!any(duplicate)) ledger$claims[[length(ledger$claims) + 1L]] <- claim
  }
  ledger
}

.library_ledger_add_questions <- function(ledger, questions, stage) {
  for (question in questions %||% list()) {
    if (!is.list(question)) next
    if (!nzchar(trimws(as.character(question$id %||% "")[[1L]]))) {
      question$id <- paste0("Q_", substr(digest::digest(list(question$field, question$question)), 1L, 12L))
    }
    prefix <- paste0(stage, "::")
    if (!startsWith(question$id, prefix) && !grepl("::", question$id, fixed = TRUE)) {
      question$id <- paste0(prefix, question$id)
    }
    question$investigation_stage <- stage
    key <- tolower(paste(question$field %||% "", question$question %||% "", sep = "|"))
    existing <- vapply(ledger$questions, function(item) {
      identical(tolower(paste(item$field %||% "", item$question %||% "", sep = "|")), key)
    }, logical(1))
    if (!any(existing)) ledger$questions[[length(ledger$questions) + 1L]] <- question
  }
  ledger
}

.library_ledger_merge_investigation <- function(ledger, result, stage) {
  ledger <- .library_ledger_add_claims(ledger, result$claims %||% list(), stage)
  ledger <- .library_ledger_add_questions(ledger, result$new_questions %||% list(), stage)
  ledger$contradictions <- c(ledger$contradictions, lapply(result$contradictions %||% list(), function(x) {
    x$investigation_stage <- stage; x
  }))
  resolved <- as.character(unlist(result$resolved_question_ids %||% character()))
  if (length(resolved)) {
    ledger$questions <- Filter(function(question) !(question$id %||% "") %in% resolved, ledger$questions)
  }
  ledger$stage_summaries[[stage]] <- list(
    coverage = result$coverage %||% 0, summary = result$summary %||% "",
    claim_count = length(result$claims %||% list()),
    contradiction_count = length(result$contradictions %||% list())
  )
  ledger
}

.library_compact_ledger <- function(ledger, max_chars = 24000L) {
  compact_claim <- function(claim) list(
    id = claim$id, domain = claim$domain %||% "other",
    field = claim$field, value = claim$value, unit = claim$unit,
    status = claim$status, model_stage = claim$model_stage,
    superseded_by = claim$superseded_by %||% NULL,
    source_locator = substr(claim$source_locator %||% "", 1L, 180L),
    evidence = substr(claim$evidence %||% "", 1L, 240L),
    confidence = claim$confidence, dependencies = utils::head(claim$dependencies %||% list(), 6L),
    alternatives = utils::head(claim$alternatives %||% list(), 4L)
  )
  claims <- lapply(ledger$claims %||% list(), compact_claim)
  confidence <- vapply(claims, function(x) suppressWarnings(as.numeric(x$confidence %||% 0)), numeric(1))
  confidence[!is.finite(confidence)] <- 0
  if (length(claims)) claims <- claims[order(confidence, decreasing = TRUE)]
  make <- function(current) list(
    source = ledger$source, model_present = ledger$model_present,
    model_probability = ledger$model_probability, model_inventory = ledger$model_inventory,
    claims = current, hypotheses = ledger$hypotheses,
    questions = ledger$questions, contradictions = ledger$contradictions,
    referenced_sources = ledger$referenced_sources,
    omitted_claim_count = length(claims) - length(current)
  )
  current <- claims
  repeat {
    payload <- make(current)
    encoded <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", digits = NA)
    if (nchar(encoded) <= max_chars || length(current) <= 12L) return(encoded)
    current <- utils::head(current, max(12L, floor(length(current) * 0.85)))
  }
}

.library_review_search_terms <- function(review) {
  questions <- c(review$missing_critical %||% list(), review$follow_up_queries %||% list())
  unique(as.character(unlist(lapply(questions, function(item) c(
    item$field %||% "", item$question %||% "", item$search_terms %||% character()
  )))))
}

.library_open_question_search_terms <- function(ledger) {
  questions <- Filter(function(item) {
    (item$priority %||% "") %in% c("critical", "high")
  }, ledger$questions %||% list())
  unique(as.character(unlist(lapply(questions, function(item) c(
    item$field %||% "", item$question %||% "", item$search_terms %||% character()
  )))))
}

.library_ledger_apply_review <- function(ledger, review, stage) {
  ledger$reviews[[stage]] <- review
  for (verdict in review$verdicts %||% list()) {
    id <- as.character(verdict$claim_id %||% "")[[1L]]
    match_index <- which(vapply(ledger$claims, function(x) identical(x$id %||% "", id), logical(1)))
    if (!length(match_index)) next
    original <- ledger$claims[[match_index[[1L]]]]
    if (identical(verdict$verdict, "contradicted")) {
      corrected <- verdict$corrected_value %||% NULL
      corrected_available <- !is.null(corrected) &&
        nzchar(trimws(as.character(corrected)[[1L]]))
      ledger$contradictions[[length(ledger$contradictions) + 1L]] <- list(
        claim_id = id, description = verdict$reason %||% "Contradicted during review",
        source_locator = verdict$source_locator %||% "", evidence = verdict$evidence %||% "",
        severity = "major", resolved = corrected_available, investigation_stage = stage
      )
      if (corrected_available) {
        replacement <- original
        replacement$id <- paste0(id, "_correction_", substr(digest::digest(corrected), 1L, 8L))
        replacement$value <- as.character(corrected)[[1L]]
        replacement$status <- "reported"
        replacement$source_locator <- verdict$source_locator %||% ""
        replacement$evidence <- verdict$evidence %||% ""
        replacement$confidence <- max(0.7, suppressWarnings(as.numeric(original$confidence %||% 0)))
        replacement$dependencies <- list(id)
        replacement$investigation_stage <- stage
        ledger$claims[[match_index[[1L]]]]$superseded_by <- replacement$id
        ledger <- .library_ledger_add_claims(ledger, list(replacement), stage)
      }
    }
  }
  resolved <- as.character(unlist(review$resolved_question_ids %||% character()))
  if (length(resolved)) {
    ledger$questions <- Filter(function(question) {
      !(question$id %||% "") %in% resolved
    }, ledger$questions)
  }
  ledger <- .library_ledger_add_questions(
    ledger, c(review$missing_critical %||% list(), review$follow_up_queries %||% list()), stage
  )
  ledger
}

.library_ledger_consistency_checks <- function(ledger) {
  claims <- Filter(function(claim) !nzchar(as.character(claim$superseded_by %||% "")[[1L]]),
                   ledger$claims %||% list())
  fields <- tolower(vapply(claims, function(x) as.character(x$field %||% "")[[1L]], character(1)))
  claim_domains <- tolower(vapply(claims, function(x) as.character(x$domain %||% "")[[1L]], character(1)))
  domains <- list(
    structure = "structural", theta = "parameters.theta", omega = "parameters.omega",
    sigma = "parameters.sigma", covariates = "covariate", population = "population",
    dosing = "dosing", reproduction = "reproduction"
  )
  coverage <- vapply(names(domains), function(domain) {
    any(claim_domains == domain) || any(startsWith(fields, domains[[domain]]))
  }, logical(1))
  reported_missing_evidence <- vapply(claims, function(claim) {
    identical(claim$status %||% "", "reported") &&
      (!nzchar(trimws(as.character(claim$source_locator %||% "")[[1L]])) ||
       !nzchar(trimws(as.character(claim$evidence %||% "")[[1L]])))
  }, logical(1))
  group_keys <- vapply(claims, function(claim) paste(
    tolower(as.character(claim$field %||% "")[[1L]]),
    tolower(as.character(claim$model_stage %||% "unknown")[[1L]]), sep = "|"
  ), character(1))
  conflicts <- list()
  scalar_field <- function(claim) {
    domain <- tolower(as.character(claim$domain %||% "")[[1L]])
    field <- tolower(as.character(claim$field %||% "")[[1L]])
    pattern <- switch(domain,
      structure = "compartment|input|route|absorption|elimination|parameterization|advan|trans|structural",
      theta = "theta|typical|clearance|volume|absorption|bioavailability|lag|half[- ]?life|parameter estimate|(^|[^a-z])cl([^a-z]|$)|(^|[^a-z])ka([^a-z]|$)",
      omega = "omega|eta|iiv|iov|interindividual|interoccasion|variab|covariance|correlation",
      sigma = "sigma|residual|error|additive|proportional",
      covariates = "covariate|exponent|coefficient|centering|effect",
      ""
    )
    nzchar(pattern) && grepl(pattern, field, perl = TRUE)
  }
  for (key in unique(group_keys[nzchar(group_keys)])) {
    subset <- claims[group_keys == key]
    subset <- Filter(scalar_field, subset)
    # Population narratives and other broad findings are not scalar fields;
    # several complementary observations may legitimately share a heading.
    if (length(subset) < 2L) next
    values <- unique(tolower(trimws(vapply(subset, function(x) as.character(x$value %||% "")[[1L]], character(1)))))
    values <- values[nzchar(values)]
    if (length(values) > 1L) conflicts[[length(conflicts) + 1L]] <- list(
      field_stage = key, values = as.list(values), claim_ids = lapply(subset, `[[`, "id")
    )
  }
  final_identified <- any(vapply(ledger$model_inventory %||% list(), function(model) {
    identical(model$role %||% "", "final")
  }, logical(1))) || any(vapply(claims, function(claim) {
    identical(claim$model_stage %||% "", "final")
  }, logical(1)))
  major_contradictions <- Filter(function(item) {
    identical(item$severity %||% "major", "major") && !isTRUE(item$resolved)
  }, ledger$contradictions %||% list())
  critical_questions <- Filter(function(item) {
    (item$priority %||% "") %in% c("critical", "high")
  }, ledger$questions %||% list())
  reviews <- ledger$reviews %||% list()
  latest_review <- if (length(reviews)) reviews[[length(reviews)]] else NULL
  review_ready <- is.null(latest_review) || isTRUE(latest_review$overall_ready)
  errors <- character()
  if (length(conflicts)) errors <- c(errors, "Conflicting values remain for the same field and model stage.")
  if (any(reported_missing_evidence)) errors <- c(errors, "Reported claims without source evidence remain.")
  if (length(major_contradictions)) errors <- c(errors, "Major evidence contradictions remain unresolved.")
  if (length(critical_questions)) errors <- c(errors, "High-priority evidence questions remain unresolved.")
  if (!review_ready) errors <- c(errors, "The latest skeptical review did not find the record ready for synthesis.")
  warnings <- character()
  if (!final_identified) warnings <- c(warnings, "The final model has not been distinguished conclusively.")
  if (mean(coverage) < 0.75) warnings <- c(warnings, "Evidence coverage is incomplete across required domains.")
  list(
    ready = !length(errors) && mean(coverage) >= 0.75 && final_identified,
    coverage = as.list(coverage), coverage_fraction = unname(mean(coverage)),
    final_model_identified = final_identified,
    skeptical_review_ready = review_ready,
    unresolved_high_priority_questions = critical_questions,
    unresolved_major_contradictions = major_contradictions,
    reported_claims_without_evidence = as.list(which(reported_missing_evidence)),
    conflicting_claims = conflicts, errors = errors, warnings = warnings
  )
}

.library_synthesis_material_domains <- function(extraction) {
  parameters <- extraction$parameters %||% list()
  structure <- extraction$structural_model %||% list()
  population <- extraction$population_details %||% list()
  present <- function(value) {
    length(value) > 0L && any(nzchar(trimws(as.character(unlist(value)))))
  }
  domains <- character()
  if (present(structure[c("advan", "trans", "compartments", "description")]) ||
      length(structure$implementations %||% list())) {
    domains <- c(domains, "structure")
  }
  if (length(parameters$theta %||% list())) domains <- c(domains, "theta")
  if (length(parameters$omega %||% list()) ||
      length(parameters$omega_covariance %||% list())) domains <- c(domains, "omega")
  if (length(parameters$sigma %||% list()) || present(extraction$residual_error)) {
    domains <- c(domains, "sigma")
  }
  if (length(extraction$covariates %||% list())) domains <- c(domains, "covariates")
  if (present(extraction$population) || !is.null(extraction$n_subjects) ||
      length(population$cohorts %||% list()) ||
      length(population$descriptors %||% list())) {
    domains <- c(domains, "population")
  }
  if (present(extraction$route) || length(extraction$dosing %||% list())) {
    domains <- c(domains, "dosing")
  }
  if (length(extraction$reproduction_targets %||% list())) {
    domains <- c(domains, "reproduction")
  }
  unique(domains)
}

.library_synthesis_binding_checks <- function(value, ledger) {
  claims <- ledger$claims %||% list()
  active <- Filter(function(claim) {
    !nzchar(trimws(as.character(claim$superseded_by %||% "")[[1L]])) &&
      !identical(claim$status %||% "", "unresolved")
  }, claims)
  active_ids <- vapply(active, function(claim) {
    as.character(claim$id %||% "")[[1L]]
  }, character(1))
  names(active) <- active_ids
  evidence <- value$field_evidence %||% list()
  references <- lapply(evidence, function(item) {
    unique(as.character(unlist(item$claim_ids %||% character())))
  })
  referenced <- unique(unlist(references, use.names = FALSE))
  invalid <- setdiff(referenced[nzchar(referenced)], active_ids)
  without_ids <- which(!vapply(references, function(ids) any(nzchar(ids)), logical(1)))
  valid_referenced <- intersect(referenced, active_ids)
  bound_domains <- unique(vapply(active[valid_referenced], function(claim) {
    as.character(claim$domain %||% "other")[[1L]]
  }, character(1)))
  required_domains <- if (isTRUE(value$model_present)) {
    .library_synthesis_material_domains(value$extraction %||% list())
  } else character()
  missing <- setdiff(required_domains, bound_domains)
  errors <- character()
  if (length(without_ids)) {
    errors <- c(errors, paste0(
      "Field-evidence records without claim IDs: ", paste(without_ids, collapse = ", "), "."
    ))
  }
  if (length(invalid)) {
    errors <- c(errors, paste0(
      "Unknown or inactive ledger claim IDs: ", paste(invalid, collapse = ", "), "."
    ))
  }
  if (length(missing)) {
    errors <- c(errors, paste0(
      "Major extraction domains without an active ledger binding: ",
      paste(missing, collapse = ", "), "."
    ))
  }
  list(
    ready = !length(errors), required_domains = required_domains,
    bound_domains = bound_domains, invalid_claim_ids = invalid,
    evidence_records_without_claim_ids = without_ids,
    missing_domains = missing, errors = errors
  )
}
