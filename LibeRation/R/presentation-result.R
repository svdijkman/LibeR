# Pure operation-result projection shared by headless comparison and the GUI.
# Engine/diagnostic values are converted to the unchanged workbench wire DTO.
.liber_result_projection <- function(result) {
  if (is.null(result)) return(list(status = "idle", message = "Ready"))
  if (inherits(result, "liber_gui_validation")) {
    return(utils::modifyList(
      list(status = "validated", message = "Model validation completed"),
      unclass(result)
    ))
  }
  if (inherits(result, "liber_gui_diagram_preview")) {
    return(list(
      status = "validated", kind = "diagram_preview",
      message = "Diagram code preview is ready",
      nonce = result$nonce, preview = result$preview,
      code_changed = isTRUE(result$code_changed)
    ))
  }
  if (inherits(result, "liber_gui_report_document")) {
    return(list(
      status = "completed", kind = "report_document",
      message = paste("Loaded report source", result$name),
      nonce = result$nonce, block_id = result$block_id,
      name = result$name, text = result$text
    ))
  }
  if (inherits(result, "liber_gui_control_export")) {
    return(list(status = "completed", kind = "control_export",
                message = paste("NONMEM control stream written to", result$path),
                path = result$path))
  }
  if (inherits(result, "liber_gui_support_bundle")) {
    return(list(
      status = "completed", kind = "support_bundle",
      message = "Redacted support bundle created", path = result$path
    ))
  }
  if (inherits(result, "liber_gui_queued")) {
    return(list(
      status = "queued", message = paste("Queued job", result$id), job_id = result$id
    ))
  }
  if (inherits(result, "error")) {
    return(list(status = "error", message = conditionMessage(result)))
  }
  if (inherits(result, "nm_npc")) {
    return(list(
      status = "completed", kind = "npc", message = "Numerical predictive check completed",
      nsim = result$nsim, outside_90 = result$outside_90,
      table = .liber_payload_rows(result$table, 5000L)
    ))
  }
  if (inherits(result, "nm_npde")) {
    return(list(
      status = "completed", kind = "npde", message = "NPDE completed",
      nsim = result$nsim, summary = as.list(result$summary),
      table = .liber_payload_rows(result$table, 5000L)
    ))
  }
  if (inherits(result, "nm_vpc_categorical")) {
    return(list(
      status = "completed", kind = "vpc_categorical",
      message = "Categorical VPC completed", nsim = result$nsim,
      outcome = result$outcome, categories = as.character(result$categories),
      observed = .liber_payload_rows(result$observed),
      simulated = .liber_payload_rows(result$simulated)
    ))
  }
  if (inherits(result, "nm_vpc_count")) {
    return(list(
      status = "completed", kind = "vpc_count", message = "Count VPC completed",
      nsim = result$nsim, outcome = result$outcome, family = result$family,
      dvid = result$dvid,
      observed = .liber_payload_rows(result$observed),
      simulated = .liber_payload_rows(result$simulated)
    ))
  }
  if (inherits(result, "nm_vpc_tte")) {
    return(list(
      status = "completed", kind = "vpc_tte", message = "TTE VPC completed",
      nsim = result$nsim, event = result$event,
      observed = .liber_payload_rows(result$observed),
      simulated = .liber_payload_rows(result$simulated)
    ))
  }
  if (inherits(result, "nm_vpc_competing")) {
    return(list(
      status = "completed", kind = "vpc_competing",
      message = "Competing-risk VPC completed", nsim = result$nsim,
      event = result$event, dvid = result$dvid,
      causes = as.character(result$causes),
      observed = .liber_payload_rows(result$observed),
      simulated = .liber_payload_rows(result$simulated)
    ))
  }
  if (inherits(result, "nm_vpc_recurrent")) {
    return(list(
      status = "completed", kind = "vpc_recurrent",
      message = "Recurrent-event VPC completed", nsim = result$nsim,
      event = result$event, dvid = result$dvid,
      observed = .liber_payload_rows(result$observed),
      simulated = .liber_payload_rows(result$simulated)
    ))
  }
  if (inherits(result, "nm_bootstrap")) {
    return(list(
      status = "completed", kind = "bootstrap", message = "Bootstrap completed",
      n = result$n, successful = result$successful, level = result$level,
      type = result$type %||% "nonparametric",
      unit = result$unit %||% "subject",
      strata = result$strata %||% character(),
      cluster = result$cluster %||% character(),
      summary = .liber_payload_rows(result$summary), errors = as.character(result$errors)
    ))
  }
  if (inherits(result, "nm_profile")) {
    return(list(
      status = "completed", kind = "profile", message = "Profile likelihood completed",
      level = result$level, intervals = .liber_payload_rows(result$intervals),
      grid = .liber_payload_rows(result$grid, 5000L)
    ))
  }
  if (inherits(result, "nm_scm")) {
    return(list(
      status = "completed", kind = "scm", message = "SCM completed",
      base_objective = result$base_objective, final_objective = result$final_objective,
      selected = .liber_payload_rows(result$selected), steps = .liber_payload_rows(result$steps),
      comparison_id = result$comparison$id %||% NULL,
      comparison_metrics = .liber_payload_rows(result$comparison$metrics %||% data.frame()),
      comparison_pairwise = .liber_payload_rows(result$comparison$pairwise %||% data.frame())
    ))
  }
  if (inherits(result, "liber_gui_comparison")) {
    return(list(
      status = "completed", kind = "comparison", message = "Estimation runs compared",
      comparison_id = result$id %||% "comparison",
      parameters = .liber_payload_rows(result$parameters),
      gof = .liber_payload_rows(result$gof),
      runs = .liber_payload_rows(result$runs),
      plots = result$plots %||% list(),
      metrics = .liber_payload_rows(result$comparison$metrics %||% data.frame()),
      pairwise = .liber_payload_rows(result$comparison$pairwise %||% data.frame())
    ))
  }
  if (inherits(result, "nm_sir")) {
    summary <- as.data.frame(result$summary, stringsAsFactors = FALSE)
    summary$parameter <- rownames(summary)
    summary <- summary[, c("parameter", setdiff(names(summary), "parameter")),
                       drop = FALSE]
    return(list(
      status = "completed", kind = "sir", message = "SIR completed",
      diagnostics = result$diagnostics,
      summary = .liber_payload_rows(summary)
    ))
  }
  if (inherits(result, "nm_ppc")) {
    return(list(
      status = "completed", kind = "ppc",
      message = "Posterior predictive checks completed",
      predictive = result$predictive, checks = .liber_payload_rows(result$checks)
    ))
  }
  if (inherits(result, "nm_waic")) {
    return(list(
      status = "completed", kind = "waic", message = "WAIC completed",
      waic = result$waic, elpd_waic = result$elpd_waic,
      p_waic = result$p_waic, se = result$se,
      pointwise = .liber_payload_rows(result$pointwise)
    ))
  }
  if (inherits(result, "nm_psis_loo")) {
    estimates <- as.data.frame(result$estimates, stringsAsFactors = FALSE)
    estimates$metric <- rownames(estimates)
    estimates <- estimates[, c("metric", setdiff(names(estimates), "metric")),
                           drop = FALSE]
    return(list(
      status = "completed", kind = "psis_loo", message = "PSIS-LOO completed",
      estimates = .liber_payload_rows(estimates),
      pareto_k = as.numeric(result$pareto_k)
    ))
  }
  if (inherits(result, "nm_report") || inherits(result, "nm_report_bundle")) {
    return(list(status = "completed", kind = "report", message = "Report generated"))
  }
  if (inherits(result, "nm_fit")) {
    etab <- nm_etab(result)
    parameters <- .liber_fit_parameter_values(result)
    return(list(
      status = if (result$convergence == 0L) "completed" else "warning",
      kind = "estimation", message = paste(result$method, "estimation completed"),
      method = result$method, objective = result$objective,
      convergence = result$convergence,
      parameters = unname(lapply(seq_along(parameters), function(i) {
        list(name = names(parameters)[[i]], value = unname(parameters[[i]]))
      })),
      shrinkage = unname(lapply(seq_along(etab$shrinkage), function(i) {
        list(name = names(etab$shrinkage)[[i]], value = etab$shrinkage[[i]])
      }))
    ))
  }
  if (inherits(result, "nm_vpc")) {
    return(list(
      status = "completed", kind = "vpc", message = "Visual predictive check completed",
      nsim = result$nsim, observed = .liber_payload_rows(result$observed),
      simulated = .liber_payload_rows(result$simulated),
      points = .liber_payload_rows(result$points %||% data.frame(), 10000L),
      pc_correct = isTRUE(result$pc_correct),
      stratify = result$stratify %||% NULL,
      stratified = unname(lapply(result$stratified %||% list(), function(item) {
        list(
          level = as.character(item$level),
          observed = .liber_payload_rows(item$observed),
          simulated = .liber_payload_rows(item$simulated),
          points = .liber_payload_rows(item$points %||% data.frame(), 10000L),
          nsim = result$nsim,
          pc_correct = isTRUE(result$pc_correct)
        )
      }))
    ))
  }
  list(
    status = "completed", kind = "simulation", message = "Simulation completed",
    rows = nrow(result), finite_predictions = sum(is.finite(result$IPRED)),
    solver = attr(result, "solver") %||% "C++"
  )
}
