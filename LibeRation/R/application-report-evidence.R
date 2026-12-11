# Saved-run evidence use cases over explicit project and documentation ports.
# Index requests retain their original lazy result-loading behavior.
.liber_project_evidence <- function(repository, project, selected_run = NULL,
                                  max_runs = 20L, max_parameters = 24L,
                                  detail = c("results", "index"), run_ids = NULL,
                                  question = NULL, knowledge) {
  detail <- match.arg(detail)
  guidance <- knowledge$guide()
  documentation <- knowledge$documentation(question)
  unavailable <- function(message = "No saved project results are available.") {
    list(
      available = FALSE, project = as.character(project %||% ""),
      project_name = "", request_id = "", message = message,
      scope = detail, run_count = 0L, included_runs = 0L,
      omitted_runs = 0L, selected_run = as.character(selected_run %||% ""),
      fit_quality_guide = guidance, documentation = documentation,
      runs = list()
    )
  }
  if (!repository$available() || !nzchar(as.character(project %||% ""))) {
    return(unavailable("No project is selected."))
  }
  repository$prepare()
  project <- as.character(project)[[1L]]
  records <- repository$list(project)
  if (!nrow(records)) return(unavailable("The selected project has no saved model versions or runs."))
  projects <- repository$list()
  project_index <- match(project, projects$id)
  project_name <- if (!is.na(project_index)) {
    as.character(projects$name[[project_index]] %||% project)
  } else project
  versions <- records[records$entry_type == "version", , drop = FALSE]
  version_labels <- stats::setNames(as.character(versions$label), as.character(versions$id))
  runs <- records[
    records$entry_type == "run" & records$has_result %in% TRUE &
      records$result_type %in% c("estimation", "simulation"), , drop = FALSE
  ]
  requested_runs <- unique(as.character(run_ids %||% character()))
  if (length(requested_runs)) {
    missing_runs <- setdiff(requested_runs, as.character(runs$id))
    if (length(missing_runs)) {
      .nm_stop("Selected report run(s) are unavailable or incomplete: ",
               paste(missing_runs, collapse = ", "), ".")
    }
    runs <- runs[match(requested_runs, as.character(runs$id)), , drop = FALSE]
  }
  if (!nrow(runs)) {
    result <- unavailable("The selected project has no completed estimation or simulation runs.")
    result$project_name <- project_name
    return(result)
  }
  order_index <- if (length(requested_runs)) seq_len(nrow(runs)) else
    order(as.character(runs$created), decreasing = TRUE, na.last = TRUE)
  selected_run <- as.character(selected_run %||% "")
  if (nzchar(selected_run) && selected_run %in% runs$id) {
    selected_index <- match(selected_run, runs$id)
    order_index <- c(selected_index, order_index[order_index != selected_index])
  }
  max_runs <- max(1L, as.integer(max_runs)[[1L]])
  omitted_runs <- max(0L, nrow(runs) - max_runs)
  runs <- runs[utils::head(order_index, max_runs), , drop = FALSE]
  diagnostic_names <- c(
    gof = "has_gof", vpc = "has_vpc", npc = "has_npc", npde = "has_npde",
    vpc_categorical = "has_vpc_categorical", vpc_count = "has_vpc_count",
    vpc_tte = "has_vpc_tte", vpc_competing = "has_vpc_competing",
    vpc_recurrent = "has_vpc_recurrent",
    bootstrap = "has_bootstrap", profile = "has_profile",
    sir = "has_sir", ppc = "has_ppc", waic = "has_waic",
    psis_loo = "has_psis_loo",
    comparison = "has_comparison",
    scm = "has_scm", covariance = "has_covariance"
  )
  summaries <- unname(lapply(seq_len(nrow(runs)), function(index) {
    metadata <- as.list(runs[index, , drop = FALSE])
    parent_id <- as.character(metadata$parent_id)
    version_label <- unname(version_labels[parent_id])
    if (!length(version_label) || is.na(version_label) || !nzchar(version_label)) {
      version_label <- parent_id
    }
    saved_diagnostics <- tryCatch(
      repository$load_diagnostics(project, as.character(metadata$id)),
      error = function(error) list()
    )
    base <- list(
      id = as.character(metadata$id), label = as.character(metadata$label),
      model_version = as.character(version_label),
      run_number = suppressWarnings(as.integer(metadata$run_number)),
      result_type = as.character(metadata$result_type),
      method = as.character(metadata$method %||% ""),
      created = as.character(metadata$created),
      diagnostics = stats::setNames(unname(lapply(diagnostic_names, function(column) {
        name <- names(diagnostic_names)[[match(column, diagnostic_names)]]
        isTRUE(metadata[[column]]) || !is.null(saved_diagnostics[[name]])
      })), names(diagnostic_names))
    )
    if (identical(detail, "index")) {
      base$result_available <- TRUE
      return(base)
    }
    opened <- tryCatch(repository$load(project, metadata$id), error = identity)
    if (inherits(opened, "error")) {
      base$result_available <- FALSE
      base$message <- conditionMessage(opened)
      return(base)
    }
    result <- opened$result
    if (inherits(result, "nm_fit")) {
      estimates <- .liber_fit_parameter_values(result)
      keep <- utils::head(seq_along(estimates), max(1L, as.integer(max_parameters)[[1L]]))
      covariance <- result$covariance %||% NULL
      se <- covariance$se %||% numeric()
      rse <- covariance$rse %||% numeric()
      parameters <- unname(lapply(keep, function(parameter) {
        name <- names(estimates)[[parameter]]
        list(
          name = name, estimate = unname(estimates[[parameter]]),
          se = if (name %in% names(se)) unname(se[[name]]) else NULL,
          rse = if (name %in% names(rse)) unname(rse[[name]]) else NULL
        )
      }))
      timing <- result$timing %||% list()
      base$result_available <- TRUE
      base$method <- .nm_fit_method_label(result)
      base$method_sequence <- as.character(result$method_sequence %||% result$method)
      base$objective <- unname(result$objective)
      base$convergence <- unname(result$convergence)
      base$iterations <- suppressWarnings(as.integer(result$iterations %||%
        result$evaluations[["gradient"]] %||% result$evaluations[["function"]] %||% NA_integer_))
      base$parameters <- parameters
      base$parameters_omitted <- max(0L, length(estimates) - length(keep))
      base$covariance <- list(
        status = if (is.null(covariance)) "not requested" else
          as.character(covariance$status %||% "completed"),
        method = if (is.null(covariance)) "" else
          toupper(as.character(covariance$type %||% ""))
      )
      base$timing_seconds <- list(
        model_fit = unname(timing$model_fit_seconds %||% NULL),
        covariance = unname(timing$covariance_seconds %||% NULL),
        total = unname(timing$total_seconds %||% NULL)
      )
      base$output_columns <- names(result$output %||% data.frame())
      if (inherits(saved_diagnostics$comparison, "nm_model_comparison")) {
        comparison <- saved_diagnostics$comparison
        base$model_comparison <- list(
          id = comparison$id,
          reference = comparison$labels[[comparison$reference]],
          metrics = .liber_payload_rows(comparison$metrics),
          pairwise = .liber_payload_rows(comparison$pairwise)
        )
      }
      if (identical(as.character(metadata$id), selected_run)) {
        base$fit_quality <- knowledge$fit_quality(result)
      }
      return(base)
    }
    if (is.data.frame(result)) {
      id_column <- if (".ID_INDEX" %in% names(result)) ".ID_INDEX" else
        if ("ID" %in% names(result)) "ID" else NULL
      base$result_available <- TRUE
      base$records <- nrow(result)
      base$subjects <- if (is.null(id_column)) NULL else length(unique(result[[id_column]]))
      base$output_columns <- names(result)
      return(base)
    }
    base$result_available <- FALSE
    base$message <- "The saved run has an unsupported result type."
    base
  }))
  list(
    available = TRUE, project = project, project_name = project_name,
    request_id = "", message = "", scope = detail,
    selected_run = selected_run, fit_quality_guide = guidance,
    documentation = documentation,
    run_count = nrow(records[records$entry_type == "run" & records$has_result %in% TRUE, , drop = FALSE]),
    included_runs = length(summaries), omitted_runs = omitted_runs,
    runs = summaries
  )
}

.liber_report_evidence <- function(repository, project, run_ids,
                                         max_parameters = 48L, knowledge) {
  run_ids <- unique(as.character(run_ids %||% character()))
  if (!length(run_ids)) {
    return(list(
      available = FALSE, project = as.character(project %||% ""),
      project_name = "", request_id = "", run_ids = character(), runs = list(),
      message = "No model runs are selected in the report workflow."
    ))
  }
  context <- .liber_project_evidence(
    repository, project, knowledge = knowledge, max_runs = length(run_ids),
    max_parameters = max_parameters, detail = "results", run_ids = run_ids
  )
  if (!isTRUE(context$available)) return(context)
  context$run_ids <- run_ids
  context$runs <- unname(lapply(context$runs, function(summary) {
    opened <- repository$load(project, summary$id)
    model <- opened$model
    result <- opened$result
    data <- opened$data
    summary$model <- list(
      name = attr(model, "name", exact = TRUE) %||% paste0("ADVAN", model$ADVAN, " model"),
      advan = model$ADVAN, trans = model$TRANS, solver = model$SOLVER,
      pred_mode = model$PRED_MODE %||% "pk",
      language = model$LANGUAGE, omega_structure = model$LIK_CONFIG$omega %||% "diagonal",
      theta_definitions = .liber_payload_rows(model$THETAS),
      omega_definitions = .liber_payload_rows(model$OMEGAS),
      sigma_definitions = .liber_payload_rows(model$SIGMAS),
      pred = as.character(model$PRED %||% ""),
      pk_source = as.character(model$PK_SOURCE %||%
        if ((model$PRED_MODE %||% "pk") %in% c("pk", "pk_pred")) model$PRED else ""),
      pred_source = as.character(model$PRED_SOURCE %||%
        if (identical(model$PRED_MODE %||% "pk", "pred")) model$PRED else ""),
      des = as.character(model$DES %||% ""),
      error = as.character(model$ERROR %||% "")
    )
    summary$data <- list(
      records = nrow(data), subjects = length(unique(data$.ID_INDEX)),
      observations = sum(data$EVID == 0L & data$MDV == 0L),
      columns = setdiff(names(data), grep("^[.]", names(data), value = TRUE))
    )
    if (inherits(result, "nm_fit")) {
      gof <- tryCatch(nm_gof(result), error = function(error) NULL)
      if (!is.null(gof)) {
        observed <- gof$EVID == 0L & gof$MDV == 0L & is.finite(gof$DV)
        gof <- gof[observed, , drop = FALSE]
        n_parameters <- sum(!result$model$THETAS$FIX) +
          sum(!result$model$SIGMAS$FIX) + sum(!result$model$OMEGAS$FIX)
        summary$gof_summary <- list(
          observations = nrow(gof), free_parameters = n_parameters,
          aic = result$objective + 2 * n_parameters,
          bic = result$objective + log(max(1, nrow(gof))) * n_parameters,
          population_rmse = sqrt(mean((gof$DV - gof$PRED)^2, na.rm = TRUE)),
          individual_rmse = sqrt(mean((gof$DV - gof$IPRED)^2, na.rm = TRUE)),
          mean_cwres = mean(gof$CWRES, na.rm = TRUE),
          sd_cwres = stats::sd(gof$CWRES, na.rm = TRUE)
        )
      }
    }
    diagnostics <- tryCatch(
      repository$load_diagnostics(project, summary$id),
      error = function(error) list()
    )
    summary$diagnostic_details <- unname(lapply(names(diagnostics), function(name) {
      item <- diagnostics[[name]]
      fields <- c("nsim", "seed", "pc_correct", "stratify", "level", "n", "status")
      details <- item[intersect(fields, names(item))]
      c(list(type = name, class = class(item)[[1L]] %||% "list"), details)
    }))
    summary
  }))
  context
}
