# Design-session operations. The mutable session-state port is supplied by the
# adapter (an environment in headless use); construction never reads it.
.lity_design_criterion <- function(type, design) {
  parameter_names <- .lity_parameter_spec(design$model)$name
  # `E` partially matches switch()'s formal `EXPR`; handle it explicitly so
  # strict partial-match checks remain quiet.
  if (identical(type, "E")) return(lity_criterion_E())
  switch(type,
    D = lity_criterion_D(), ED = lity_criterion_ED(),
    A = lity_criterion_A(),
    Ds = lity_criterion_Ds(parameter_names[grepl("^THETA", parameter_names)]),
    c = lity_criterion_c(c(1, rep(0, max(0, length(parameter_names) - 1L)))),
    L = lity_criterion_L(diag(length(parameter_names))),
    rse = lity_criterion_rse(), max_rse = lity_criterion_rse(summary = "max"),
    prediction_variance = lity_criterion_prediction(c(1, rep(0, max(0, length(parameter_names) - 1L)))),
    bayesian = lity_criterion_bayesian(), robust = lity_criterion_robust(),
    minimax = lity_criterion_minimax(), maximin = lity_criterion_maximin(),
    model_average = lity_criterion_model_average(),
    precision_probability = lity_criterion_precision_probability(),
    T = lity_criterion_discrimination("T"), KL = lity_criterion_discrimination("KL"),
    model_discrimination = lity_criterion_discrimination("model_discrimination"),
    power = lity_criterion_power(c(1, rep(0, max(0, length(parameter_names) - 1L)))),
    superiority = lity_criterion_power(c(1, rep(0, max(0, length(parameter_names) - 1L))), kind = "superiority"),
    noninferiority = lity_criterion_power(c(1, rep(0, max(0, length(parameter_names) - 1L))), kind = "noninferiority"),
    correct_dose = lity_criterion_correct_dose(
      design$endpoints[[1L]]$target %||% list(lower = 0, upper = Inf)
    ),
    target_attainment = lity_criterion_target(design$endpoints[[1L]]$target %||% list(lower = 0, upper = Inf)),
    expected_utility = lity_criterion_expected_utility(design$endpoints[[1L]]$target %||% list(lower = 0, upper = Inf)),
    cost = lity_criterion_cost(), burden = lity_criterion_burden(),
    compound = lity_criterion_compound(list(information = lity_criterion_D(), cost = lity_criterion_cost()),
                                       weights = c(0.8, 0.2), reference = c(1, max(.lity_design_cost(design), 1))),
    pareto = lity_criterion_pareto(list(information = lity_criterion_D(), cost = lity_criterion_cost())),
    lity_criterion_D()
  )
}

.lity_design_session <- function(state, repository) {
  invalidate_design <- function(text, level = "success") {
    state$evaluation <- NULL
    state$optimisation <- NULL
    state$simulation <- NULL
    state$revision <- state$revision + 1L
    state$status <- list(level = level, text = text)
    invisible(NULL)
  }
  design_dirty <- function() {
    !nzchar(state$saved_hash) ||
      !identical(.lity_hash(state$design), state$saved_hash)
  }
  refresh_design_history <- function(record = NULL) {
    state$design_history <- repository$history()
    if (!is.null(record)) {
      state$current_series <- record$series_id
      state$current_version <- record$version_id
      state$saved_hash <- record$design_hash
    }
    invisible(record)
  }
  save_design_version <- function(series_id = NULL, series_name = NULL,
                                  label = NULL) {
    state$design$metadata$design_criterion <- state$criterion
    record <- repository$save_version(
      state$design, series_id = series_id,
      series_name = series_name, label = label
    )
    refresh_design_history(record)
    record
  }

  handle <- function(action, event) {
    if (action == "set_criterion") {
      state$criterion <- .lity_design_criterion(as.character(event$type), state$design)
      state$design$metadata$design_criterion <- state$criterion
      invalidate_design(
    paste("Selected", state$criterion$name, "\u2014 evaluation is now out of date"),
    "info"
      )
    } else if (action == "set_design_identity") {
      state$design$name <- .lity_scalar(event$name, "name")
      state$design$description <- .lity_scalar(
    event$description %||% "", "description", TRUE
      )
      invalidate_design("Updated design identity")
    } else if (action == "model_edit") {
      state$design <- .lity_design_update_model(state$design, event)
      state$criterion <- .lity_design_criterion(
    state$criterion$type, state$design
      )
      invalidate_design("Validated and applied model changes")
    } else if (action == "wizard_apply") {
      state$design <- .lity_gui_apply_design_template(
    state$design, event
      )
      state$criterion <- .lity_design_criterion(
    state$criterion$type, state$design
      )
      state$model_candidate <- NULL
      invalidate_design(paste(
    "Loaded", state$design$name,
    "as a fully editable design"
      ))
    } else if (action == "edit_arm") {
      arm_id <- as.character(event$id); arm <- state$design$arms[[arm_id]]
      if (is.null(arm)) .lity_stop("Unknown arm.")
      size <- as.integer(event$size); if (!is.na(size) && size >= 0) arm$size <- size
      times <- suppressWarnings(as.numeric(strsplit(gsub("[[:space:]]", "", event$times %||% ""), ",", fixed = TRUE)[[1L]]))
      rows <- which(arm$events$EVID == 0 & arm$events$MDV == 0)
      if (length(times) == length(rows) && all(is.finite(times))) arm$events$TIME[rows] <- times
      dose <- as.numeric(event$dose); dose_rows <- which(arm$events$EVID != 0)
      if (length(dose_rows) && is.finite(dose) && dose >= 0) arm$events$AMT[dose_rows[[1L]]] <- dose
      arm$events <- arm$events[order(arm$events$TIME, -arm$events$EVID), , drop = FALSE]
      state$design$arms[[arm_id]] <- arm
      invalidate_design(paste("Updated", arm$name))
    } else if (action == "arm_save") {
      state$design <- .lity_design_upsert_arm(state$design, event)
      invalidate_design(
    paste(if (nzchar(as.character(event$id %||% ""))) "Updated" else "Added",
          trimws(as.character(event$name %||% "design arm")))
      )
    } else if (action == "arm_delete") {
      id <- as.character(event$id %||% "")[[1L]]
      label <- state$design$arms[[id]]$name %||% id
      state$design <- .lity_design_remove_arm(state$design, id)
      invalidate_design(paste("Deleted", label), "warning")
    } else if (action == "endpoint_save") {
      state$design <- .lity_design_upsert_endpoint(state$design, event)
      invalidate_design(
    paste(if (nzchar(as.character(event$id %||% ""))) "Updated" else "Added",
          trimws(as.character(event$name %||% "endpoint")))
      )
    } else if (action == "endpoint_delete") {
      id <- as.character(event$id %||% "")[[1L]]
      label <- state$design$endpoints[[id]]$name %||% id
      state$design <- .lity_design_remove_endpoint(state$design, id)
      invalidate_design(paste("Deleted", label), "warning")
    } else if (action == "scenario_save") {
      state$design <- .lity_design_upsert_scenario(state$design, event)
      invalidate_design(
    paste(if (nzchar(as.character(event$id %||% ""))) "Updated" else "Added",
          trimws(as.character(event$name %||% "scenario")))
      )
    } else if (action == "scenario_delete") {
      id <- as.character(event$id %||% "")[[1L]]
      label <- state$design$scenarios[[id]]$name %||% id
      state$design <- .lity_design_remove_scenario(state$design, id)
      invalidate_design(paste("Deleted", label), "warning")
    } else if (action == "variable_save") {
      state$design <- .lity_design_upsert_variable(state$design, event)
      invalidate_design(
    paste(if (nzchar(as.character(event$id %||% ""))) "Updated" else "Added",
          trimws(as.character(event$name %||% "design variable")))
      )
    } else if (action == "variable_delete") {
      id <- as.character(event$id %||% "")[[1L]]
      label <- state$design$variables[[id]]$name %||% id
      state$design <- .lity_design_remove_variable(state$design, id)
      invalidate_design(paste("Deleted", label), "warning")
    } else if (action == "constraint_save") {
      state$design <- .lity_design_upsert_constraint(state$design, event)
      invalidate_design(
    paste(if (nzchar(as.character(event$id %||% ""))) "Updated" else "Added",
          trimws(as.character(event$name %||% "constraint")))
      )
    } else if (action == "constraint_delete") {
      id <- as.character(event$id %||% "")[[1L]]
      label <- state$design$constraints[[id]]$name %||% id
      state$design <- .lity_design_remove_constraint(state$design, id)
      invalidate_design(paste("Deleted", label), "warning")
    } else if (action == "design_save_version") {
      new_series <- isTRUE(event$newSeries)
      series_id <- if (!new_series && nzchar(state$current_series)) {
    state$current_series
      } else {
    NULL
      }
      record <- save_design_version(
    series_id = series_id,
    series_name = trimws(as.character(
      event$seriesName %||% state$design$name
    )[[1L]]),
    label = trimws(as.character(event$label %||% "")[[1L]])
      )
      state$status <- list(
    level = "success",
    text = paste("Saved", record$series_name, "\u2014", record$label)
      )
    } else if (action == "design_switch") {
      target_series <- as.character(event$seriesId %||% "")[[1L]]
      target_version <- as.character(event$versionId %||% "latest")[[1L]]
      resolution <- tolower(as.character(event$resolution %||% "")[[1L]])
      if (design_dirty() && !resolution %in% c("save", "discard")) {
    .lity_stop(
      "This design has unsaved changes. Save a new version or ",
      "explicitly discard the changes before switching."
    )
      }
      if (identical(resolution, "save")) {
    save_design_version(
      series_id = if (nzchar(state$current_series)) {
        state$current_series
      } else {
        NULL
      },
      series_name = state$design$name
    )
      }
      loaded <- repository$load_version(target_series, target_version)
      selected <- repository$history()
      selected <- selected[
    selected$series_id == target_series &
      selected$version_id == target_version,
    , drop = FALSE
      ]
      if (nrow(selected) != 1L) {
    .lity_stop("The selected design version is no longer available.")
      }
      state$design <- loaded
      restored_criterion <- state$design$metadata$design_criterion %||% NULL
      state$criterion <- if (inherits(restored_criterion, "lity_criterion")) {
    restored_criterion
      } else {
    .lity_design_criterion(state$criterion$type, state$design)
      }
      state$evaluation <- state$optimisation <- state$simulation <- NULL
      state$model_candidate <- NULL
      state$design_history <- repository$history()
      state$current_series <- target_series
      state$current_version <- target_version
      state$saved_hash <- .lity_hash(loaded)
      state$revision <- state$revision + 1L
      state$status <- list(
    level = "success",
    text = paste("Loaded", selected$series_name[[1L]], "\u2014",
                 selected$label[[1L]])
      )
    } else if (action == "save") {
      path <- repository$file_path(as.character(event$path))
      repository$save_file(state$design, path)
      state$status <- list(level = "success", text = paste("Saved design to", path))
    } else if (action == "load") {
      loaded <- repository$load_file(as.character(event$path))
      validation <- lity_validate(loaded)
      if (!validation$valid) .lity_stop("Saved design is invalid.")
      state$design <- loaded; state$evaluation <- state$optimisation <- state$simulation <- NULL
      restored_criterion <- state$design$metadata$design_criterion %||% NULL
      state$criterion <- if (inherits(restored_criterion, "lity_criterion")) {
    restored_criterion
      } else {
    .lity_design_criterion(state$criterion$type, state$design)
      }
      state$model_candidate <- NULL
      state$current_series <- ""
      state$current_version <- ""
      state$saved_hash <- .lity_hash(loaded)
      state$revision <- state$revision + 1L
      state$status <- list(level = "success", text = paste("Loaded", loaded$name))
    } else if (action == "reset") {
      if (!identical(as.character(event$confirmation %||% ""), "YES")) {
    .lity_stop("Type YES to confirm resetting the design.")
      }
      state$design <- lity_example()$design; state$criterion <- lity_criterion_D()
      state$evaluation <- state$optimisation <- state$simulation <- NULL
      state$model_candidate <- NULL
      state$current_series <- ""
      state$current_version <- ""
      state$saved_hash <- ""
      state$revision <- state$revision + 1L
      state$status <- list(level = "info", text = "Teaching example restored")
    }
    invisible(NULL)
  }
  list(handle = handle, dirty = design_dirty)
}
