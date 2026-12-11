# Evidence commands preserve immutable ledger, revision and audit ordering.
.lator_evidence_service <- function(state, repository, therapy,
                                   require_selection, invalidate_workspace_data) {
  restore_therapy <- function(...) therapy$restore(...)
  restore_model_selection <- function(...) therapy$restore_model(...)
  handle <- function(action, event) {
    if (action == "add_event") {
      require_selection(state$patient_id)
      patient <- repository$patient_get(state$patient_id)
      if (event$type %in% c("dose", "concentration")) {
    medications <- lator_patient_medications(patient)
    treatment_drug <- trimws(as.character(
      event$treatment_drug %||% event$name %||% ""
    ))
    medication_key <- if (nzchar(treatment_drug)) {
      .lator_drug_key(treatment_drug)
    } else ""
    medication <- medications[
      medications$key == medication_key, , drop = FALSE
    ]
    if (nrow(medication) != 1L) {
      .lator_stop(
        "Dose and TDM evidence must reference a medication already ",
        "added to this patient treatment profile."
      )
    }
    allowed_analytes <- unique(c(
      medication$drug[[1L]],
      strsplit(
        medication$monitoring_analytes[[1L]] %||% "",
        "|", fixed = TRUE
      )[[1L]]
    ))
    allowed_analytes <- allowed_analytes[nzchar(allowed_analytes)]
    if (identical(event$type, "dose")) {
      event$name <- medication$drug[[1L]]
    } else if (!tolower(trimws(as.character(event$name))) %in%
               tolower(allowed_analytes)) {
      .lator_stop(
        "The selected TDM analyte is not registered for ",
        medication$drug[[1L]], "."
      )
    }
      }
      value <- if (is.null(event$value) || !nzchar(as.character(event$value))) NA_real_ else as.numeric(event$value)
      metadata <- list()
      if (event$type == "dose") {
    dosing_interval <- suppressWarnings(as.numeric(
      event$dosing_interval %||% ""
    ))
    if (!length(dosing_interval) || is.na(dosing_interval)) {
      dosing_interval <- 0
    }
    if (!is.finite(dosing_interval) || dosing_interval < 0) {
      .lator_stop("Dosing interval must be a non-negative number of hours.")
    }
    steady_state <- isTRUE(event$steady_state)
    if (steady_state && dosing_interval <= 0) {
      .lator_stop(
        "A positive dosing interval is required for a steady-state dose."
      )
    }
    metadata <- list(
      route = event$route %||% "oral",
      cmt = as.integer(event$cmt %||% 1L),
      rate = as.numeric(event$rate %||% 0),
      ii = dosing_interval,
      ss = as.integer(steady_state),
      drug = medication$drug[[1L]],
      therapeutic_class = medication$therapeutic_class[[1L]]
    )
      }
      if (event$type == "concentration") metadata <- list(
    drug = medication$drug[[1L]],
    analyte = as.character(event$name)
      )
      patient <- lator_patient_add_event(
    patient, event$type, as.numeric(event$time), event$name %||% "", value,
    event$unit %||% "", missing_reason = event$missing_reason %||% "", metadata = metadata
      )
      patient <- repository$patient_save(patient)
      invalidate_workspace_data()
      if (identical(event$type, "dose")) {
    restore_therapy(
      state$patient_id, preferred_drug = event$name,
      prompt_if_missing = TRUE
    )
    restore_model_selection(state$patient_id)
      }
      state$status <- list(
    level = "success",
    text = paste("Evidence added to the immutable timeline - revision", patient$revision)
      )
    } else if (action == "correct_event") {
      require_selection(state$patient_id)
      patient <- repository$patient_get(state$patient_id)
      event_id <- .lator_scalar(
    event$event_id %||% "", "event_id", max_chars = 128L
      )
      reason <- .lator_scalar(
    event$reason %||% "", "reason", max_chars = 1000L
      )
      actor <- .lator_scalar(
    event$actor %||% "local-clinician", "actor", max_chars = 128L
      )
      entered_in_error <- isTRUE(event$entered_in_error)
      active_events <- .lator_active_events(patient)
      active_ids <- vapply(
    active_events, `[[`, character(1), "event_id"
      )
      location <- match(event_id, active_ids)
      if (is.na(location)) {
    .lator_stop(
      "This evidence is no longer active. Refresh the ledger and ",
      "amend its current replacement instead."
    )
      }
      original <- active_events[[location]]
      replacement <- list()
      corrected_type <- original$type
      if (!entered_in_error) {
    corrected_name <- as.character(
      event$name %||% original$name
    )
    metadata <- list()
    if (corrected_type %in% c("dose", "concentration")) {
      medications <- lator_patient_medications(patient)
      treatment_drug <- trimws(as.character(
        event$treatment_drug %||%
          original$metadata$drug %||% corrected_name
      ))
      medication <- medications[
        medications$key == .lator_drug_key(treatment_drug),
        , drop = FALSE
      ]
      if (nrow(medication) != 1L) {
        .lator_stop(
          "Corrected dose and TDM evidence must reference a ",
          "medication already added to this patient."
        )
      }
      allowed_analytes <- unique(c(
        medication$drug[[1L]],
        strsplit(
          medication$monitoring_analytes[[1L]] %||% "",
          "|", fixed = TRUE
        )[[1L]]
      ))
      allowed_analytes <- allowed_analytes[nzchar(allowed_analytes)]
      if (identical(corrected_type, "dose")) {
        corrected_name <- medication$drug[[1L]]
        dosing_interval <- suppressWarnings(as.numeric(
          event$dosing_interval %||% original$metadata$ii %||% 0
        ))
        if (!is.finite(dosing_interval) || dosing_interval < 0) {
          .lator_stop(
            "Dosing interval must be a non-negative number of hours."
          )
        }
        steady_state <- isTRUE(event$steady_state)
        if (steady_state && dosing_interval <= 0) {
          .lator_stop(
            "A positive dosing interval is required for a ",
            "steady-state dose."
          )
        }
        metadata <- list(
          route = event$route %||%
            original$metadata$route %||% "oral",
          cmt = as.integer(
            event$cmt %||% original$metadata$cmt %||% 1L
          ),
          rate = as.numeric(
            event$rate %||% original$metadata$rate %||% 0
          ),
          ii = dosing_interval,
          ss = as.integer(steady_state),
          drug = medication$drug[[1L]],
          therapeutic_class =
            medication$therapeutic_class[[1L]]
        )
      } else {
        if (!tolower(trimws(corrected_name)) %in%
            tolower(allowed_analytes)) {
          .lator_stop(
            "The corrected TDM analyte is not registered for ",
            medication$drug[[1L]], "."
          )
        }
        metadata <- list(
          drug = medication$drug[[1L]],
          analyte = corrected_name
        )
      }
    }
    corrected_value <- if (
      is.null(event$value) ||
        !nzchar(trimws(as.character(event$value)))
    ) {
      NA_real_
    } else suppressWarnings(as.numeric(event$value))
    replacement <- list(
      time = as.numeric(event$time),
      name = corrected_name,
      value = corrected_value,
      unit = as.character(event$unit %||% original$unit),
      source = as.character(event$source %||% original$source),
      missing_reason = as.character(
        event$missing_reason %||% original$missing_reason
      ),
      metadata = metadata
    )
      }
      patient <- lator_patient_correct_event(
    patient, event_id = event_id, reason = reason,
    replacement = replacement,
    entered_in_error = entered_in_error, actor = actor
      )
      correction_event <- Filter(function(item) {
    identical(
      as.character(item$supersedes %||% ""), event_id
    )
      }, patient$events)[[1L]]
      patient <- repository$patient_save(patient, actor = actor
      )
      repository$audit("evidence_corrected", "patient",
    patient$patient_id,
    detail = list(
      patient_revision = patient$revision,
      original_event_id = event_id,
      correction_event_id = correction_event$event_id,
      correction_action = if (entered_in_error) {
        "entered_in_error"
      } else "replacement",
      reason = reason
    ),
    actor = actor
      )
      invalidate_workspace_data()
      state$regimen <- NULL
      state$selected_candidate <- NULL
      state$prediction <- NULL
      if (identical(corrected_type, "dose")) {
    restore_therapy(
      state$patient_id,
      preferred_drug = correction_event$metadata$drug %||%
        original$metadata$drug %||% original$name,
      prompt_if_missing = FALSE
    )
    restore_model_selection(state$patient_id)
      }
      state$status <- list(
    level = "success",
    text = paste(
      if (entered_in_error) {
        "Evidence marked as entered in error"
      } else "Evidence corrected",
      "- original retained - revision", patient$revision
    )
      )
    }
    invisible(NULL)
  }
  list(handle = handle)
}
