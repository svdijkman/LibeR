# Run comparison preparation; storage and result projection are explicit ports.
.liber_compare_runs <- function(repository, project, ids, view) {
  repository$prepare()
  ids <- unique(as.character(ids))
  if (length(ids) != 2L) {
    .nm_stop("Select exactly two estimation runs to compare.")
  }
  entries <- lapply(ids, function(id) repository$load(project, id))
  fits <- lapply(entries, `[[`, "result")
  if (any(!vapply(fits, inherits, logical(1), "nm_fit"))) {
    .nm_stop("Both selected runs must contain estimation results.")
  }
  labels <- make.unique(vapply(
    entries, function(entry) entry$label, character(1)
  ))
  gof_frames <- lapply(fits, nm_gof)
  vectors <- lapply(fits, .liber_fit_parameter_values)
  parameter_names <- unique(unlist(lapply(vectors, names), use.names = FALSE))
  parameters <- data.frame(
    Parameter = parameter_names, stringsAsFactors = FALSE
  )
  for (index in seq_along(vectors)) {
    parameters[[labels[[index]]]] <- unname(
      vectors[[index]][parameter_names]
    )
    covariance <- fits[[index]]$covariance
    if (!is.null(covariance$se)) {
      parameters[[paste(labels[[index]], "SE")]] <- unname(
        covariance$se[parameter_names]
      )
      parameters[[paste(labels[[index]], "RSE")]] <- unname(
        covariance$rse[parameter_names]
      )
    }
  }
  gof_summary <- function(fit, gof) {
    observed <- gof$EVID == 0L & gof$MDV == 0L & is.finite(gof$DV)
    gof <- gof[observed, , drop = FALSE]
    n_parameters <- sum(!fit$model$THETAS$FIX) +
      sum(!fit$model$SIGMAS$FIX) + sum(!fit$model$OMEGAS$FIX)
    n_observations <- nrow(gof)
    likelihood_objective <- .nm_fit_likelihood_comparable(fit)
    c(
      `Reported objective` = fit$objective,
      OFV = if (likelihood_objective) fit$objective else NA_real_,
      AIC = if (likelihood_objective) {
        fit$objective + 2 * n_parameters
      } else NA_real_,
      BIC = if (likelihood_objective) {
        fit$objective + log(max(1, n_observations)) * n_parameters
      } else NA_real_,
      `Free parameters` = n_parameters,
      Observations = n_observations,
      `Population RMSE` = sqrt(mean(
        (gof$DV - gof$PRED)^2, na.rm = TRUE
      )),
      `Individual RMSE` = sqrt(mean(
        (gof$DV - gof$IPRED)^2, na.rm = TRUE
      )),
      `Mean WRES` = mean(gof$WRES, na.rm = TRUE),
      `SD WRES` = stats::sd(gof$WRES, na.rm = TRUE),
      `Mean IWRES` = mean(gof$IWRES, na.rm = TRUE),
      `SD IWRES` = stats::sd(gof$IWRES, na.rm = TRUE),
      `Mean CWRES` = mean(gof$CWRES, na.rm = TRUE),
      `SD CWRES` = stats::sd(gof$CWRES, na.rm = TRUE)
    )
  }
  summaries <- Map(gof_summary, fits, gof_frames)
  metric_names <- unique(unlist(lapply(summaries, names), use.names = FALSE))
  gof <- data.frame(Metric = metric_names, stringsAsFactors = FALSE)
  for (index in seq_along(summaries)) {
    gof[[labels[[index]]]] <- unname(summaries[[index]][metric_names])
  }
  runs <- data.frame(
    Run = labels,
    Method = vapply(fits, function(fit) fit$method, character(1)),
    Objective = vapply(fits, function(fit) fit$objective, numeric(1)),
    Convergence = vapply(fits, function(fit) fit$convergence, integer(1)),
    stringsAsFactors = FALSE
  )
  plots <- list(gof = unname(Map(function(label, frame) {
    list(
      label = label,
      fit = list(
        available = TRUE, gof_loaded = TRUE,
        gof = .liber_payload_rows(frame, 5000L)
      )
    )
  }, labels, gof_frames)))
  run_diagnostics <- lapply(ids, function(id) {
    repository$load_diagnostics(project, id)
  })
  comparison_object <- nm_compare(
    fits, labels = labels, reference = 1L, nested = FALSE,
    diagnostics = stats::setNames(run_diagnostics, labels)
  )
  for (kind in c(
    "vpc", "vpc_categorical", "vpc_count", "vpc_tte",
    "vpc_competing", "vpc_recurrent", "npde", "npc"
  )) {
    if (all(vapply(
      run_diagnostics, function(item) !is.null(item[[kind]]), logical(1)
    ))) {
      plots[[kind]] <- unname(Map(function(label, item) {
        list(label = label, result = view$result(item[[kind]]))
      }, labels, run_diagnostics))
    }
  }
  structure(
    list(
      id = paste0(
        format(Sys.time(), "%Y%m%d%H%M%OS3"), "-",
        sample.int(999999L, 1L)
      ),
      parameters = parameters, gof = gof, runs = runs, plots = plots,
      comparison = summary(comparison_object),
      comparison_object = comparison_object
    ),
    class = "liber_gui_comparison"
  )
}
