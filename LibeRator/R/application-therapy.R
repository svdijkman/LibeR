# Patient-therapy use cases. Session state is an explicit mutable port;
# repository/library/selection requirements are supplied by the adapter.
# Construction is lazy and never reads workspace or reactive state.
.lator_therapy_service <- function(state, repository, library, defaults,
                                  capabilities, require_selection,
                                  invalidate_workspace_data, library_root = NULL) {
  model_library_available <- capabilities$model_library_available
  model_library_reason <- capabilities$model_library_reason
  model_discovery <- capabilities$model_discovery
  model_discovery_reason <- capabilities$model_discovery_reason
  available_endpoints <- function() {
    patient_keys <- names(state$patient_endpoints %||% list())
    c(
      state$patient_endpoints %||% list(),
      state$endpoints[setdiff(names(state$endpoints), patient_keys)]
    )
  }
  restore_therapy <- function(patient_id, preferred_drug = NULL,
                              prompt_if_missing = FALSE) {
    state$drug_id <- NULL
    state$endpoint_id <- NULL
    state$patient_endpoints <- list()
    state$model_id <- NULL
    state$model_selection <- NULL
    state$model_library <- list()
    state$model_library_loaded <- FALSE
    if (is.null(patient_id) || !length(patient_id) ||
        is.na(patient_id[[1L]]) || !nzchar(patient_id[[1L]])) {
      return(invisible(NULL))
    }
    patient <- repository$patient_get(patient_id[[1L]])
    medications <- lator_patient_medications(patient)
    if (!nrow(medications)) return(invisible(NULL))
    preferred_key <- if (!is.null(preferred_drug) && length(preferred_drug) &&
                          !is.na(preferred_drug[[1L]]) &&
                          nzchar(preferred_drug[[1L]])) {
      candidate <- as.character(preferred_drug[[1L]])
      if (candidate %in% medications$key) candidate else .lator_drug_key(candidate)
    } else ""
    index <- match(preferred_key, medications$key)
    if (is.na(index)) index <- 1L
    medication <- medications[index, , drop = FALSE]
    state$drug_id <- medication$key[[1L]]
    endpoint_key <- medication$endpoint_key[[1L]]
    profile <- lator_patient_endpoint_get(
      patient, medication$drug[[1L]]
    )
    history <- profile$endpoint_history %||% list()
    for (selection in history) {
      history_key <- as.character(selection$endpoint_key %||% "")
      history_endpoint <- selection$endpoint_snapshot %||% NULL
      if (nzchar(history_key) && !is.null(history_endpoint)) {
        history_endpoint <- tryCatch(
          lator_endpoint_validate(history_endpoint),
          error = function(error) NULL
        )
        if (!is.null(history_endpoint)) {
          state$patient_endpoints[[history_key]] <- history_endpoint
        }
      }
    }
    endpoint_snapshot <- profile$endpoint_snapshot %||% NULL
    if (!is.null(endpoint_snapshot)) {
      endpoint_snapshot <- lator_endpoint_validate(endpoint_snapshot)
      state$patient_endpoints[[endpoint_key]] <- endpoint_snapshot
      state$endpoint_id <- endpoint_key
    } else if (nzchar(endpoint_key) &&
               endpoint_key %in% names(state$endpoints)) {
      state$endpoint_id <- endpoint_key
    } else if (isTRUE(prompt_if_missing)) {
      state$endpoint_prompt <- as.integer(state$endpoint_prompt %||% 0L) + 1L
    }
    state$regimen <- NULL
    state$selected_candidate <- NULL
    state$prediction <- NULL
    invisible(medication)
  }
  persist_endpoint_preference <- function(endpoint_key = NULL,
                                          endpoint = NULL,
                                          actor = "endpoint-selection") {
    require_selection(state$patient_id, state$drug_id)
    endpoints <- available_endpoints()
    if (is.null(endpoint)) endpoint <- endpoints[[endpoint_key]]
    if (is.null(endpoint)) .lator_stop("Unknown endpoint: ", endpoint_key)
    endpoint <- lator_endpoint_validate(endpoint)
    patient <- repository$patient_get(state$patient_id)
    medications <- lator_patient_medications(patient)
    medication <- medications[
      medications$key == state$drug_id, , drop = FALSE
    ]
    if (nrow(medication) != 1L) {
      .lator_stop("The selected medication is no longer on the patient timeline.")
    }
    existing <- lator_patient_endpoint_get(
      patient, medication$drug[[1L]]
    )
    instance_key <- .lator_patient_endpoint_instance_key(
      patient, medication$drug[[1L]], endpoint
    )
    if (!is.null(existing) &&
        !is.null(existing$endpoint_snapshot) &&
        identical(existing$endpoint_hash, .lator_hash(endpoint))) {
      state$patient_endpoints[[existing$endpoint_key]] <- endpoint
      return(existing$endpoint_key)
    }
    patient <- lator_patient_endpoint_set(
      patient, medication$drug[[1L]], instance_key, endpoint,
      therapeutic_class = medication$therapeutic_class[[1L]]
    )
    saved <- repository$patient_save(patient,
      expected_revision = patient$revision,
      actor = actor
    )
    state$patient_endpoints[[instance_key]] <- endpoint
    invalidate_workspace_data()
    instance_key
  }
  persist_model_preference <- function(
      model_id, actor = "model-selection") {
    require_selection(state$patient_id, state$drug_id)
    model_id <- as.character(model_id %||% "")
    model_id <- if (length(model_id) && !is.na(model_id[[1L]])) {
      model_id[[1L]]
    } else ""
    if (nzchar(model_id) && !model_id %in% names(state$models)) {
      .lator_stop("Unknown population model: ", model_id)
    }
    patient <- repository$patient_get(state$patient_id)
    medications <- lator_patient_medications(patient)
    medication <- medications[
      medications$key == state$drug_id, , drop = FALSE
    ]
    if (nrow(medication) != 1L) {
      .lator_stop(
        "The selected medication is no longer on the patient timeline."
      )
    }
    model_hash <- if (nzchar(model_id)) {
      .lator_hash(state$models[[model_id]])
    } else ""
    existing <- .lator_patient_model_get(
      patient, medication$drug[[1L]]
    )
    if (!is.null(existing) &&
        identical(existing$model_id, model_id) &&
        identical(existing$model_hash, model_hash)) {
      return(model_id)
    }
    patient <- .lator_patient_model_set(
      patient, medication$drug[[1L]], model_id, model_hash
    )
    repository$patient_save(patient,
      expected_revision = patient$revision, actor = actor
    )
    invalidate_workspace_data()
    model_id
  }
  restore_model_selection <- function(patient_id) {
    state$model_selection <- NULL
    if (is.null(patient_id) || !length(patient_id) || is.na(patient_id[[1L]]) ||
        !nzchar(patient_id[[1L]])) return(invisible(NULL))
    patient_id <- as.character(patient_id[[1L]])
    patient <- repository$patient_get(patient_id)
    medications <- lator_patient_medications(patient)
    medication <- medications[
      medications$key == state$drug_id, , drop = FALSE
    ]
    preference <- if (nrow(medication) == 1L) {
      .lator_patient_model_get(patient, medication$drug[[1L]])
    } else NULL
    if (!is.null(preference) && nzchar(preference$model_id)) {
      if (preference$model_id %in% names(state$models)) {
        current_hash <- .lator_hash(state$models[[preference$model_id]])
        if (!nzchar(preference$model_hash) ||
            identical(preference$model_hash, current_hash)) {
          state$model_id <- preference$model_id
          return(invisible(preference))
        }
        state$status <- list(
          level = "warning",
          text = paste(
            "The previously selected population model has changed;",
            "review and select it again"
          )
        )
        return(invisible(preference))
      }
    }
    selections <- patient$model_selections %||% list()
    if (!is.null(state$drug_id) && length(selections)) {
      selections <- Filter(function(selection) {
        drug <- as.character(selection$endpoint$drug %||% "")
        nzchar(drug) && identical(.lator_drug_key(drug), state$drug_id)
      }, selections)
    }
    if (!length(selections)) return(invisible(NULL))
    selection <- utils::tail(selections, 1L)[[1L]]
    state$model_selection <- selection
    if (!identical(selection$status, "selected") ||
        !nzchar(selection$selected_model_id %||% "")) {
      return(invisible(selection))
    }
    key <- .lator_selection_model_key(selection)
    if (key %in% names(state$models)) {
      state$model_id <- key
      return(invisible(selection))
    }
    imported <- tryCatch({
      arguments <- list(
        library_id = selection$selected_model_id,
        qualification_id = selection$selected_qualification_id
      )
      if (!is.null(library_root)) arguments$root <- library_root
      do.call(library$import, arguments)
    }, error = function(error) NULL)
    if (!is.null(imported)) {
      if (!is.null(state$drug_id)) {
        medications <- lator_patient_medications(patient)
        medication <- medications[
          medications$key == state$drug_id, , drop = FALSE
        ]
        if (nrow(medication) == 1L) {
          attr(imported, "lator_medications") <-
            medication$drug[[1L]]
        }
      }
      state$models[[key]] <- imported
      state$model_id <- key
    }
    invisible(selection)
  }
  hydrate <- function(workspace) {
    registered_models <- repository$registered_models()
    registered_endpoints <- repository$registered_endpoints()
    hydrated_models <- c(registered_models, defaults$models[setdiff(names(defaults$models), names(registered_models))])
    hydrated_endpoints <- c(registered_endpoints, defaults$endpoints[setdiff(names(defaults$endpoints), names(registered_endpoints))])
    patients <- repository$patient_list()
    if (!is.null(defaults$teaching) && !nrow(patients)) {
      teaching_patient <- lator_patient_endpoint_set(
        defaults$teaching$patient, defaults$teaching$endpoint$drug,
        defaults$teaching_endpoint_id, defaults$teaching$endpoint,
        therapeutic_class = "antiseizure"
      )
      teaching_patient <- repository$patient_save(teaching_patient,
                                             actor = "synthetic-teaching-seed")
      patients <- repository$patient_list()
      invalidate_workspace_data()
      state$status <- list(
        level = "info",
        text = paste("Loaded synthetic teaching patient", teaching_patient$patient_id)
      )
    }
    state$models <- hydrated_models
    state$endpoints <- hydrated_endpoints
    state$patient_id <- if (nrow(patients)) {
      patients$patient_id[[1L]]
    } else NULL
    restore_therapy(state$patient_id, prompt_if_missing = FALSE)
    restore_model_selection(state$patient_id)
  }

  handle <- function(action, event) {
    if (action == "select_patient") {
      state$patient_id <- as.character(event$id); state$regimen <- NULL
      state$selected_candidate <- NULL; state$prediction <- NULL
      restore_therapy(
    state$patient_id, prompt_if_missing = TRUE
      )
      restore_model_selection(state$patient_id)
    } else if (action == "delete_patient") {
      require_selection(state$patient_id)
      deleted_id <- state$patient_id
      repository$patient_delete(deleted_id,
    confirmation = as.character(event$confirmation %||% ""),
    actor = "patient-deletion"
      )
      patients <- repository$patient_list()
      state$patient_id <- if (nrow(patients)) {
    patients$patient_id[[1L]]
      } else NULL
      restore_therapy(state$patient_id, prompt_if_missing = FALSE)
      restore_model_selection(state$patient_id)
      invalidate_workspace_data()
      state$status <- list(
    level = "success",
    text = paste("Deleted patient", deleted_id)
      )
    } else if (action == "select_drug") {
      require_selection(state$patient_id)
      restore_therapy(
    state$patient_id,
    preferred_drug = as.character(event$id %||% ""),
    prompt_if_missing = TRUE
      )
      restore_model_selection(state$patient_id)
    } else if (action == "select_model") {
      state$model_id <- persist_model_preference(
    as.character(event$id %||% ""),
    actor = "manual-model-selection"
      )
      state$regimen <- NULL
      state$selected_candidate <- NULL; state$prediction <- NULL
    } else if (action == "load_model_library") {
      require_selection(state$patient_id, state$drug_id)
      if (!isTRUE(model_library_available)) {
    .lator_stop(model_library_reason)
      }
      patient <- repository$patient_get(state$patient_id)
      medications <- lator_patient_medications(patient)
      medication <- medications[
    medications$key == state$drug_id, , drop = FALSE
      ]
      if (nrow(medication) != 1L) {
    .lator_stop("The selected medication is no longer on the patient timeline.")
      }
      arguments <- list(drug = medication$drug[[1L]])
      if (!is.null(library_root)) arguments$root <- library_root
      state$model_library <- do.call(library$list_for_drug, arguments
      )
      state$model_library_loaded <- TRUE
    } else if (action == "model_import_library") {
      require_selection(state$patient_id, state$drug_id)
      if (!isTRUE(model_library_available)) {
    .lator_stop(model_library_reason)
      }
      patient <- repository$patient_get(state$patient_id)
      medications <- lator_patient_medications(patient)
      medication <- medications[
    medications$key == state$drug_id, , drop = FALSE
      ]
      if (nrow(medication) != 1L) {
    .lator_stop("The selected medication is no longer on the patient timeline.")
      }
      arguments <- list(drug = medication$drug[[1L]])
      if (!is.null(library_root)) arguments$root <- library_root
      scoped_models <- do.call(library$list_for_drug, arguments)
      library_id <- .lator_scalar(event$library_id, "library_id")
      selected <- Filter(function(item) {
    identical(item$id, library_id)
      }, scoped_models)
      if (length(selected) != 1L) {
    .lator_stop(
      "The requested LibeRary model is not scoped to the selected medication."
    )
      }
      selected <- selected[[1L]]
      if (isTRUE(selected$researchAcknowledgementRequired) &&
      !isTRUE(event$acknowledge_research)) {
    .lator_stop(
      "Acknowledge the Research status before importing this review-stage model."
    )
      }
      import_arguments <- list(
    library_id = library_id,
    allow_unvalidated = isTRUE(
      selected$researchAcknowledgementRequired
    )
      )
      if (!is.null(library_root)) import_arguments$root <- library_root
      model <- do.call(library$import, import_arguments)
      attr(model, "lator_medications") <- medication$drug[[1L]]
      model_key <- paste0("liberary-", library_id)
      provenance <- attr(
    model, "library_provenance", exact = TRUE
      ) %||% list()
      provenance$selection_mode <- "manual"
      provenance$selected_medication <- medication$drug[[1L]]
      repository$model_register(model, id = model_key,
    name = attr(model, "name", exact = TRUE) %||% selected$title,
    qualification = list(
      status = if (isTRUE(selected$clinicallyQualified)) {
        "qualified"
      } else "research",
      catalogue_status = selected$status,
      clinical_status = selected$clinicalStatus
    ),
    endpoint_ids = state$endpoint_id %||% character(),
    provenance = provenance,
    actor = "manual-model-selection"
      )
      state$models[[model_key]] <- model
      state$model_id <- persist_model_preference(
    model_key, actor = "manual-model-selection"
      )
      state$model_selection <- NULL
      state$regimen <- NULL
      state$selected_candidate <- NULL
      state$prediction <- NULL
      state$status <- list(
    level = if (isTRUE(selected$clinicallyQualified)) {
      "success"
    } else "warning",
    text = paste("Selected LibeRary model", selected$title)
      )
    } else if (action == "model_create_template") {
      require_selection(state$patient_id, state$drug_id)
      patient <- repository$patient_get(state$patient_id)
      medications <- lator_patient_medications(patient)
      medication <- medications[
    medications$key == state$drug_id, , drop = FALSE
      ]
      if (nrow(medication) != 1L) {
    .lator_stop("The selected medication is no longer on the patient timeline.")
      }
      model <- .lator_model_from_template_event(event)
      attr(model, "lator_medications") <- medication$drug[[1L]]
      model_key <- .lator_id("manual-model")
      template_id <- as.character(
    event$template_id %||% paste0("ADVAN", event$advan %||% "")
      )
      repository$model_register(model, id = model_key,
    name = attr(model, "name", exact = TRUE) %||% model_key,
    qualification = list(
      status = "research",
      source = "manual-liberation-template"
    ),
    endpoint_ids = state$endpoint_id %||% character(),
    provenance = list(
      source = "LibeRation",
      creation = "template",
      template = template_id,
      selected_medication = medication$drug[[1L]],
      created_at = .lator_now()
    ),
    actor = "manual-model-template"
      )
      state$models[[model_key]] <- model
      state$model_id <- persist_model_preference(
    model_key, actor = "manual-model-template"
      )
      state$model_selection <- NULL
      state$regimen <- NULL
      state$selected_candidate <- NULL
      state$prediction <- NULL
      state$status <- list(
    level = "success",
    text = paste(
      "Created and selected",
      attr(model, "name", exact = TRUE) %||% "model",
      "from a LibeRation template"
    )
      )
    } else if (action == "select_endpoint") {
      endpoint_key <- as.character(event$id %||% "")
      if (!nzchar(endpoint_key)) {
    state$endpoint_id <- NULL
    state$model_selection <- NULL
    return()
      }
      state$endpoint_id <- persist_endpoint_preference(endpoint_key)
      state$regimen <- NULL
      state$selected_candidate <- NULL; state$prediction <- NULL
      state$model_selection <- NULL
    } else if (action == "new_patient") {
      patient <- lator_patient_new(event$patient_id, event$study_id %||% "", event$label %||% "")
      patient <- repository$patient_save(patient)
      state$patient_id <- patient$patient_id
      restore_therapy(state$patient_id, prompt_if_missing = FALSE)
      invalidate_workspace_data()
      state$status <- list(level = "success", text = paste("Created", patient$patient_id))
    } else if (action == "add_medication") {
      require_selection(state$patient_id)
      drug <- trimws(as.character(event$drug %||% ""))
      therapeutic_class <- trimws(as.character(
    event$therapeutic_class %||% ""
      ))
      if (!nzchar(therapeutic_class)) {
    preset <- .lator_endpoint_preset_for_drug(drug)
    therapeutic_class <- as.character(
      preset$therapeutic_class %||% ""
    )
      }
      patient <- repository$patient_get(state$patient_id)
      patient <- lator_patient_medication_add(
    patient, drug, therapeutic_class = therapeutic_class,
    monitoring_analytes = trimws(strsplit(
      as.character(event$monitoring_analytes %||% ""),
      "[;\r\n]+", perl = TRUE
    )[[1L]])
      )
      patient <- repository$patient_save(patient,
    expected_revision = patient$revision,
    actor = "medication-addition"
      )
      invalidate_workspace_data()
      restore_therapy(
    state$patient_id, preferred_drug = drug,
    prompt_if_missing = isTRUE(event$configure_endpoint)
      )
      restore_model_selection(state$patient_id)
      state$status <- list(
    level = "success",
    text = paste(
      "Added", drug, "to the patient treatment profile",
      if (isTRUE(event$configure_endpoint)) "- choose an endpoint next"
      else ""
    )
      )
    } else if (action %in% c(
          "create_endpoint_set", "revise_endpoint_set"
        )) {
      require_selection(state$patient_id, state$drug_id)
      revising <- identical(action, "revise_endpoint_set")
      original_key <- as.character(event$original_key %||% "")
      available <- available_endpoints()
      original <- if (revising && nzchar(original_key)) {
    available[[original_key]]
      } else NULL
      if (revising &&
      (is.null(original) ||
       !identical(original$kind, "multi_endpoint") ||
       !identical(original_key, state$endpoint_id))) {
    .lator_stop(
      "The multi-endpoint objective being modified is no longer selected."
    )
      }
      patient <- repository$patient_get(state$patient_id)
      medications <- lator_patient_medications(patient)
      medication <- medications[
    medications$key == state$drug_id, , drop = FALSE
      ]
      if (nrow(medication) != 1L) {
    .lator_stop(
      "The selected medication is no longer on the patient timeline."
    )
      }
      component_input <- event$components %||% list()
      if (!is.list(component_input) || length(component_input) < 2L) {
    .lator_stop("Select at least two endpoint components.")
      }
      components <- lapply(component_input, function(item) {
    key <- as.character(item$endpoint_key %||% "")
    definition <- available[[key]]
    if (is.null(definition) ||
        identical(definition$kind, "multi_endpoint") ||
        !identical(
          .lator_drug_key(definition$drug),
          medication$key[[1L]]
        )) {
      .lator_stop(
        "Every objective component must be an available endpoint ",
        "for the selected medication."
      )
    }
    lator_endpoint_component(
      definition,
      role = as.character(item$role %||% "secondary"),
      weight = as.numeric(item$weight %||% 1),
      hard_constraint = isTRUE(item$hard_constraint),
      minimum_attainment = as.numeric(
        item$minimum_attainment %||% 0.9
      )
    )
      })
      name <- .lator_scalar(
    event$name, "name", max_chars = 256L
      )
      version <- .lator_scalar(
    event$version %||% "1.0.0", "version", max_chars = 32L
      )
      source <- .lator_scalar(
    event$source, "source", max_chars = 1000L
      )
      objective_id <- if (revising) original$id else paste0(
    "objective-", medication$key[[1L]], "-",
    gsub(
      "(^-+|-+$)", "",
      gsub("[^a-z0-9]+", "-", tolower(name))
    )
      )
      endpoint <- lator_endpoint_set(
    id = objective_id, name = name,
    drug = medication$drug[[1L]], components = components,
    source = source,
    status = as.character(event$status %||% "draft"),
    version = version,
    metadata = if (revising) list(
      supersedes_endpoint_key = original_key,
      patient_specific_revision = TRUE
    ) else list(patient_specific_objective = TRUE)
      )
      current_profile <- lator_patient_endpoint_get(
    patient, medication$drug[[1L]]
      )
      history <- current_profile$endpoint_history %||% list()
      identity_exists <- any(vapply(history, function(item) {
    identical(item$endpoint_id, endpoint$id) &&
      identical(item$endpoint_version, endpoint$version)
      }, logical(1)))
      if (identity_exists) {
    .lator_stop(
      "Endpoint objective ", endpoint$id, "@", endpoint$version,
      " already exists for this patient and medication. ",
      "Use a new objective version."
    )
      }
      state$endpoint_id <- persist_endpoint_preference(
    endpoint = endpoint,
    actor = if (revising) {
      "multi-endpoint-modification"
    } else "multi-endpoint-creation"
      )
      state$model_selection <- NULL
      state$regimen <- NULL
      state$selected_candidate <- NULL
      state$prediction <- NULL
      state$status <- list(
    level = "success",
    text = paste(
      if (revising) {
        "Saved and selected revised multi-endpoint objective"
      } else "Created and selected multi-endpoint objective",
      endpoint$name, paste0("v", endpoint$version)
    )
      )
    } else if (action %in% c("create_endpoint", "revise_endpoint")) {
      require_selection(state$patient_id, state$drug_id)
      revising <- identical(action, "revise_endpoint")
      original_key <- as.character(event$original_key %||% "")
      original <- if (revising && nzchar(original_key)) {
    available_endpoints()[[original_key]]
      } else NULL
      if (revising && (is.null(original) ||
                   !identical(original_key, state$endpoint_id))) {
    .lator_stop(
      "The endpoint being modified is no longer the selected endpoint."
    )
      }
      endpoint <- .lator_endpoint_from_template(
    as.character(event$template_id %||% ""),
    event$values %||% list()
      )
      if (revising) {
    if (!identical(endpoint$id, original$id) ||
        !identical(
          .lator_drug_key(endpoint$drug),
          .lator_drug_key(original$drug)
        )) {
      .lator_stop(
        "Endpoint modification cannot change its medication or identity."
      )
    }
    endpoint$metadata$supersedes_endpoint_key <- original_key
    endpoint$metadata$patient_specific_revision <- TRUE
      }
      patient <- repository$patient_get(state$patient_id)
      current_profile <- lator_patient_endpoint_get(
    patient, endpoint$drug
      )
      history <- current_profile$endpoint_history %||% list()
      identity_exists <- any(vapply(history, function(item) {
    identical(item$endpoint_id, endpoint$id) &&
      identical(item$endpoint_version, endpoint$version)
      }, logical(1)))
      if (identity_exists) {
    .lator_stop(
      "Endpoint ", endpoint$id, "@", endpoint$version,
      " already exists for this patient and medication. Use a new endpoint version."
    )
      }
      medication <- lator_patient_medications(patient)
      medication <- medication[
    medication$key == state$drug_id, , drop = FALSE
      ]
      if (nrow(medication) != 1L ||
      !identical(
        .lator_drug_key(endpoint$drug),
        medication$key[[1L]]
      )) {
    .lator_stop(
      "The configured endpoint must match the selected medication."
    )
      }
      state$endpoint_id <- persist_endpoint_preference(
    endpoint = endpoint,
    actor = if (revising) "endpoint-modification" else
      "endpoint-library"
      )
      state$model_selection <- NULL
      state$regimen <- NULL
      state$selected_candidate <- NULL
      state$prediction <- NULL
      state$status <- list(
    level = "success",
    text = paste(
      if (revising) "Saved and selected revised endpoint" else
        "Created and selected endpoint",
      endpoint$name, paste0("v", endpoint$version)
    )
      )
    } else if (action == "auto_select_model") {
      require_selection(state$patient_id, state$endpoint_id)
      if (!isTRUE(model_discovery)) {
    .lator_stop(model_discovery_reason)
      }
      patient <- repository$patient_get(state$patient_id)
      arguments <- list(
    patient = patient,
    endpoint = available_endpoints()[[state$endpoint_id]]
      )
      if (!is.null(library_root)) arguments$root <- library_root
      selection <- do.call(library$select, arguments)
      repository$selection_save(patient, selection, actor = "model-selection"
      )
      state$model_selection <- selection
      invalidate_workspace_data()
      if (identical(selection$status, "selected")) {
    import_arguments <- list(
      library_id = selection$selected_model_id,
      qualification_id = selection$selected_qualification_id
    )
    if (!is.null(library_root)) import_arguments$root <- library_root
    selected_model <- do.call(library$import, import_arguments)
    medications <- lator_patient_medications(patient)
    medication <- medications[
      medications$key == state$drug_id, , drop = FALSE
    ]
    if (nrow(medication) == 1L) {
      attr(selected_model, "lator_medications") <-
        medication$drug[[1L]]
    }
    model_key <- .lator_selection_model_key(selection)
    selected_candidate <- Filter(function(candidate) {
      identical(candidate$id, selection$selected_model_id) &&
        identical(
          candidate$qualification_id,
          selection$selected_qualification_id
        )
    }, selection$candidates)
    selected_qualification <- if (length(selected_candidate)) {
      selected_candidate[[1L]]$qualification
    } else list(status = "qualified")
    repository$model_register(selected_model, id = model_key,
      name = attr(selected_model, "name", exact = TRUE) %||%
        selection$selected_model_id,
      qualification = selected_qualification,
      endpoint_ids = state$endpoint_id,
      provenance = attr(
        selected_model, "library_provenance", exact = TRUE
      ) %||% list(),
      actor = "model-selection"
    )
    state$models[[model_key]] <- selected_model
    state$model_id <- persist_model_preference(
      model_key, actor = "model-selection"
    )
    state$status <- list(
      level = "success",
      text = paste("Selected qualified model", selection$selected_model_id)
    )
      } else {
    state$model_id <- NULL
    state$status <- list(
      level = "warning",
      text = if (identical(selection$status, "multiple_suitable_models")) {
        "Several qualified models are similarly suitable; automatic selection was withheld"
      } else {
        "No suitable qualified LibeRary model is available for this patient context"
      }
    )
      }
    }
    if (!identical(action, "load_model_library")) {
      state$selection_revision <- (state$selection_revision %||% 0L) + 1L
    }
    invisible(NULL)
  }
  list(handle = handle, hydrate = hydrate, endpoints = available_endpoints,
       restore = restore_therapy, restore_model = restore_model_selection)
}
