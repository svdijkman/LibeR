# Model/design compatibility and adaptation rules; no catalogue or UI I/O.
.lity_model_outcomes <- function(model) {
  outcomes <- model$OUTCOMES %||% list()
  if (length(outcomes)) {
    return(lapply(seq_along(outcomes), function(i) {
      outcome <- outcomes[[i]]
      outcome_names <- names(outcomes)
      fallback_name <- if (!is.null(outcome_names) &&
                           length(outcome_names) >= i &&
                           nzchar(outcome_names[[i]])) {
        outcome_names[[i]]
      } else paste("Outcome", i)
      list(
        name = as.character(outcome$name %||% fallback_name),
        family = as.character(outcome$family %||% "continuous"),
        dvid = as.integer(outcome$dvid %||% i)
      )
    }))
  }
  if (!is.null(model$HMM_CONFIG)) {
    states <- length(model$HMM_CONFIG$states %||% c(1, 2))
    return(list(list(name = "Hidden state emission",
                          family = if (states <= 2L) "bernoulli" else "ordinal",
                          dvid = 1L)))
  }
  list(list(name = "Continuous outcome", family = "normal", dvid = 1L))
}

.lity_covariate_default <- function(name) {
  upper <- toupper(name)
  if (upper %in% c("WT", "WEIGHT", "WTKG")) return(70)
  if (upper %in% c("AGE", "AGEYR")) return(40)
  if (upper %in% c("SEX", "MALE", "FEMALE", "GENOTYPE")) return(0)
  1
}

.lity_model_compatibility <- function(design, model) {
  available <- unique(unlist(lapply(design$arms, function(arm) names(arm$events))))
  required <- unique(as.character(model$COVARIATES %||% character()))
  missing <- setdiff(required, available)
  covariates <- lapply(missing, function(name) list(
    name = name, suggested = .lity_covariate_default(name)
  ))
  warnings <- character()
  old_dose <- as.integer(design$model$DOSECMP %||% 1L)
  old_obs <- as.integer(design$model$OBSCMP %||% old_dose)
  new_dose <- as.integer(model$DOSECMP %||% 1L)
  new_obs <- as.integer(model$OBSCMP %||% new_dose)
  if (!identical(old_dose, new_dose) || !identical(old_obs, new_obs)) {
    warnings <- c(warnings, paste0(
      "Schedule compartments will be remapped from dose/observation ",
      old_dose, "/", old_obs, " to ", new_dose, "/", new_obs, "."
    ))
  }
  if (length(missing)) {
    warnings <- c(warnings,
      "Required covariates are absent from the current schedules; provide design values below.")
  }
  if (length(design$alternative_models)) {
    warnings <- c(warnings, "Existing alternative models will be cleared because they belong to the previous primary model.")
  }
  if (!is.null(design$prior_fim)) {
    warnings <- c(warnings, "The prior information matrix will be cleared because its parameter dimensions may no longer match.")
  }
  list(valid = TRUE, requiredCovariates = covariates, warnings = warnings)
}

.lity_endpoints_from_model <- function(model, current) {
  outcomes <- .lity_model_outcomes(model)
  explicit <- length(model$OUTCOMES %||% list()) || !is.null(model$HMM_CONFIG)
  if (!explicit) return(current)
  endpoints <- lapply(seq_along(outcomes), function(i) {
    outcome <- outcomes[[i]]
    family <- tolower(outcome$family)
    type <- if (family %in% c("bernoulli", "binary")) "binary" else
      if (family %in% c("categorical", "ordinal", "markov",
                        "continuous_time_markov")) "ordinal" else
      if (family %in% c("poisson", "negative_binomial", "binomial",
                        "zero_inflated_poisson", "hurdle")) "count" else
      if (family %in% c("tte", "time_to_event", "competing_risks")) "time_to_event" else
      if (family %in% c("recurrent_event")) "recurrent_event" else "continuous"
    thresholds <- if (identical(type, "ordinal")) c(-0.5, 0.5) else NULL
    lity_endpoint(
      outcome$name, type = type, dvid = as.integer(outcome$dvid %||% i),
      thresholds = thresholds,
      distribution = if (type == "continuous") family else NULL,
      metadata = list(source = "model", family = family)
    )
  })
  names(endpoints) <- make.unique(vapply(endpoints, `[[`, character(1), "name"))
  endpoints
}

.lity_apply_model <- function(design, model, provenance, covariates = list()) {
  compatibility <- .lity_model_compatibility(design, model)
  provided <- names(covariates)
  missing <- vapply(compatibility$requiredCovariates, `[[`, character(1), "name")
  unresolved <- setdiff(missing, provided)
  if (length(unresolved)) {
    .lity_stop("Provide design values for required covariates: ",
               paste(unresolved, collapse = ", "), ".")
  }
  new_dose <- as.integer(model$DOSECMP %||% 1L)
  new_obs <- as.integer(model$OBSCMP %||% new_dose)
  for (id in names(design$arms)) {
    arm <- design$arms[[id]]
    dose_rows <- arm$events$EVID != 0
    observation_rows <- arm$events$EVID == 0
    arm$events$CMT[dose_rows] <- new_dose
    arm$events$CMT[observation_rows] <- new_obs
    for (name in missing) {
      value <- suppressWarnings(as.numeric(covariates[[name]]))
      if (length(value) != 1L || !is.finite(value)) {
        .lity_stop("Covariate `", name, "` requires one finite design value.")
      }
      arm$events[[name]] <- value
    }
    design$arms[[id]] <- arm
  }
  for (i in seq_along(design$scenarios)) {
    design$scenarios[[i]]$theta <- NULL
    design$scenarios[[i]]$omega <- NULL
    design$scenarios[[i]]$sigma <- NULL
    design$scenarios[[i]]$model <- NULL
  }
  old_hash <- .lity_hash(design$model)
  design$model <- model
  design$endpoints <- .lity_endpoints_from_model(model, design$endpoints)
  design$alternative_models <- list()
  design$prior_fim <- NULL
  design$id <- .lity_id("design")
  history <- design$metadata$model_history %||% list()
  history[[length(history) + 1L]] <- list(
    changed_at = .lity_now(), previous_hash = old_hash,
    model_hash = .lity_hash(model), provenance = provenance,
    compatibility_warnings = compatibility$warnings
  )
  design$metadata$model_provenance <- provenance
  design$metadata$model_history <- history
  validation <- lity_validate(design)
  if (!validation$valid) {
    .lity_stop("The selected model is incompatible with the current design: ",
               paste(validation$errors, collapse = "; "))
  }
  design
}
