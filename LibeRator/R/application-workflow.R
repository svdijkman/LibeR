# Patient/drug/revision/assessment keyed calculation lifecycle. Numerical
# engines remain separate; all queue and durable effects use explicit ports.
.lator_workflow_service <- function(state, repository, therapy, executor,
                                   require_selection, invalidate_workspace_data,
                                   notify_error = function(message) invisible(NULL)) {
  available_endpoints <- function() therapy$endpoints()
  handle <- function(action, event) {
    if (action == "assess") {
      require_selection(state$patient_id, state$model_id, state$endpoint_id)
      patient <- repository$patient_get(state$patient_id)
      endpoint <- available_endpoints()[[state$endpoint_id]]
      assessment_mode <- as.character(event$mode %||% "static")
      if (identical(assessment_mode, "dynamic")) {
    dynamic_status <- .lator_dynamic_evidence_status(
      patient, endpoint$drug
    )
    if (!isTRUE(dynamic_status$ready)) {
      .lator_stop(dynamic_status$reason)
    }
      }
      observation_scope <- as.character(
    event$profile_observation_scope %||% "automatic"
      )
      observation_count <- suppressWarnings(as.integer(
    event$profile_observation_count %||% 2L
      ))
      observation_since <- suppressWarnings(as.numeric(
    event$profile_observation_since %||% NA_real_
      ))
      covariate_method <- match.arg(
    as.character(event$covariate_method %||% "none"),
    c("none", "locf")
      )
      covariate_max_age <- suppressWarnings(as.numeric(
    event$covariate_max_age %||% 720
      ))
      if (identical(covariate_method, "locf") &&
      (!is.finite(covariate_max_age) || covariate_max_age <= 0)) {
    .lator_stop("LOCF requires a positive finite maximum covariate age.")
      }
      model_covariates <- as.character(
    state$models[[state$model_id]]$COVARIATES %||% character()
      )
      covariate_policies <- stats::setNames(lapply(
    model_covariates, function(name) list(
      method = covariate_method,
      max_age = if (identical(covariate_method, "locf")) {
        covariate_max_age
      } else Inf
    )
      ), model_covariates)
      executor$start(
        "LibeRator", ".lator_execute_operation",
    args = list(
      operation = "assess",
      arguments = list(
        patient = patient,
        model = state$models[[state$model_id]],
        endpoint = endpoint,
        mode = assessment_mode,
        process_scale = as.numeric(event$process_scale %||% 0.1),
        covariate_policies = covariate_policies,
        profile_observation_scope = observation_scope,
        profile_observation_count = observation_count,
        profile_observation_since = observation_since
      )
    ),
    label = paste(assessment_mode, "patient assessment"),
    metadata = list(
      operation = "assess",
      selection_revision = state$selection_revision,
      patient_id = patient$patient_id,
      patient_revision = patient$revision,
      drug_id = state$drug_id,
      model_id = state$model_id,
      endpoint_id = state$endpoint_id
    )
      )
      executor$signal()
      executor$notify()
    } else if (action == "optimise") {
      require_selection(state$patient_id, state$drug_id)
      patient <- repository$patient_get(state$patient_id)
      assessment <- .lator_latest_therapy_assessment(patient, state$drug_id)
      if (is.null(assessment)) {
    .lator_stop("Run an individual assessment for this medication first.")
      }
      parse_numbers <- function(value) as.numeric(strsplit(gsub("[[:space:]]", "", value), ",", fixed = TRUE)[[1L]])
      candidates <- lator_regimen_candidates(
    parse_numbers(event$amounts), parse_numbers(event$intervals),
    horizon = as.numeric(event$horizon %||% 168)
      )
      executor$start(
        "LibeRator", ".lator_execute_operation",
    args = list(
      operation = "optimise",
      arguments = list(
        assessment = assessment,
        patient = patient,
        candidates = candidates,
        nsim = as.integer(event$nsim %||% 100L),
        grid_step = as.numeric(event$grid_step %||% 0.5),
        residual = isTRUE(event$residual)
      )
    ),
    label = "Candidate regimen comparison",
    metadata = list(
      operation = "optimise",
      selection_revision = state$selection_revision,
      patient_id = patient$patient_id,
      patient_revision = patient$revision,
      drug_id = state$drug_id,
      model_id = state$model_id,
      endpoint_id = state$endpoint_id,
      assessment_id = assessment$assessment_id
    )
      )
      executor$signal()
      state$selected_candidate <- NULL
      state$prediction <- NULL
      executor$notify()
    } else if (action == "select_regimen") {
      require_selection(state$regimen)
      candidate_id <- as.character(event$id %||% "")
      if (!candidate_id %in% state$regimen$summary$candidate_id) .lator_stop("Unknown regimen candidate.")
      selected <- as.character(
    state$selected_candidate %||% character()
      )
      if (candidate_id %in% selected) {
    selected <- setdiff(selected, candidate_id)
      } else {
    selected <- c(selected, candidate_id)
      }
      state$selected_candidate <- selected
      state$selection_revision <- (state$selection_revision %||% 0L) + 1L
      predictions <- state$prediction %||% list()
      if (length(predictions) && !is.null(names(predictions))) {
    state$prediction <- predictions[
      intersect(selected, names(predictions))
    ]
      } else {
    state$prediction <- NULL
      }
      state$status <- list(
    level = "info",
    text = if (length(selected)) {
      paste(length(selected), "regimen(s) selected for prediction")
    } else "No regimens selected"
      )
    } else if (action == "predict_regimen") {
      require_selection(state$regimen, state$selected_candidate)
      patient <- repository$patient_get(state$patient_id)
      if (!is.null(state$regimen_revision) &&
          !identical(state$regimen_revision, patient$revision)) {
        .lator_stop("Patient evidence changed. Compare regimens again before predicting.")
      }
      executor$start(
        "LibeRator", ".lator_execute_operation",
    args = list(
      operation = "predict",
      arguments = list(
        regimen = state$regimen,
        candidate_id = as.character(state$selected_candidate)
      )
    ),
    label = "Selected-regimen future prediction",
    metadata = list(
      operation = "predict",
      selection_revision = state$selection_revision,
      patient_id = state$patient_id,
      patient_revision = patient$revision,
      drug_id = state$drug_id,
      model_id = state$model_id,
      endpoint_id = state$endpoint_id,
      candidate_id = as.character(state$selected_candidate),
      assessment_id = state$regimen$assessment_id
    )
      )
      executor$signal()
      executor$notify()
    } else if (action == "cancel_task") {
      if (executor$cancel(event$id)) {
    state$status <- list(
      level = "warning", text = "Background calculation cancelled"
    )
    executor$notify()
      }
    }
    invisible(NULL)
  }
  accept <- function(job) {
    if (!job$status %in% c("completed", "failed")) return(invisible(NULL))
    operation <- job$metadata$operation
    if (!identical(job$metadata$patient_id, state$patient_id)) {
      state$status <- list(
        level = "warning",
        text = "The active patient changed; the stale result was discarded"
      )
      return(invisible(NULL))
    }
    if (nzchar(as.character(job$metadata$drug_id %||% "")) &&
        !identical(job$metadata$drug_id, state$drug_id)) {
      state$status <- list(
        level = "warning",
        text = "The active medication changed; the stale result was discarded"
      )
      return(invisible(NULL))
    }
    if (!identical(job$metadata$selection_revision, state$selection_revision) ||
        !identical(job$metadata$model_id, state$model_id) ||
        !identical(job$metadata$endpoint_id, state$endpoint_id)) {
      state$status <- list(level = "warning", text = "The selection changed; the stale result was discarded")
      return(invisible(NULL))
    }
    patient <- repository$patient_get(state$patient_id)
    same_revision <- identical(as.integer(patient$revision), as.integer(job$metadata$patient_revision))
    if (identical(operation, "assess") && !same_revision) {
      state$status <- list(
        level = "warning",
        text = paste(
          "New patient evidence was recorded while the assessment ran;",
          "the stale posterior was discarded"
        )
      )
      return(invisible(NULL))
    }
    if (operation %in% c("optimise", "predict")) {
      latest <- .lator_latest_therapy_assessment(patient, state$drug_id)
      if (!same_revision || is.null(latest) ||
          !identical(latest$assessment_id, job$metadata$assessment_id)) {
        state$status <- list(
          level = "warning",
          text = "The patient assessment changed; the stale regimen result was discarded"
        )
        return(invisible(NULL))
      }
    }
    if (identical(operation, "predict") &&
        (is.null(state$regimen) ||
         !setequal(as.character(state$selected_candidate), as.character(job$metadata$candidate_id)) ||
         !identical(state$regimen$assessment_id, job$metadata$assessment_id))) {
      state$status <- list(
        level = "warning",
        text = "The selected regimen changed; the stale prediction was discarded"
      )
      return(invisible(NULL))
    }
    if (identical(job$status, "failed")) {
      state$status <- list(level = "error", text = job$error)
      notify_error(job$error)
      return(invisible(NULL))
    }
    if (identical(operation, "assess")) {
      assessment <- job$result
      assessment$patient_revision <- patient$revision + 1L
      patient$assessments <- c(patient$assessments, list(assessment))
      repository$patient_save(patient,
        expected_revision = patient$revision,
        actor = "local-session"
      )
      state$regimen <- NULL
      state$selected_candidate <- NULL
      state$prediction <- NULL
      invalidate_workspace_data()
      state$status <- list(
        level = "success",
        text = paste(
          "Assessment completed in",
          round(
            assessment$diagnostics$elapsed_total_seconds, 2
          ), "s"
        )
      )
    } else if (identical(operation, "optimise")) {
      state$regimen <- job$result
      state$regimen_revision <- patient$revision
      state$selected_candidate <- NULL
      state$prediction <- NULL
      state$status <- list(
        level = "success",
        text = paste(
          "Regimen comparison completed;",
          "select a regimen to forecast"
        )
      )
    } else if (identical(operation, "predict")) {
      state$prediction <- job$result
      state$status <- list(
        level = "success",
        text = paste(
          length(state$prediction),
          "future regimen prediction(s) ready"
        )
      )
    }
    invisible(NULL)
  }
  list(handle = handle, accept = accept)
}
