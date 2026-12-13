# Headless operation execution; legacy GUI worker names are adapters only.
.liber_execute_operation <- function(operation, arguments) {
  operation <- match.arg(operation, c(
    "simulate", "estimate", "estimate_sequence", "diagnostics",
    "uncertainty", "scm", "comparison", "gof", "hmm", "kalman",
    "report", "report_design", "ai_context", "report_ai_context"
  ))
  if (!is.list(arguments)) {
    .nm_stop("Background GUI task arguments must be a list.")
  }
  switch(
    operation,
    simulate = do.call(
      .nm_engine_run,
      list(
        engine = arguments$engine %||% "liber", operation = "simulate",
        model = arguments$model, data = arguments$data,
        arguments = arguments$args
      )
    ),
    estimate = do.call(
      .nm_engine_run,
      list(
        engine = arguments$engine %||% "liber", operation = "estimate",
        model = arguments$model, data = arguments$data,
        arguments = arguments$args
      )
    ),
    estimate_sequence = do.call(
      .nm_engine_run,
      list(
        engine = arguments$engine %||% "liber", operation = "estimate",
        model = arguments$model, data = arguments$data,
        arguments = arguments$args
      )
    ),
    diagnostics = .liber_execute_diagnostics(
      arguments$fit, arguments$options
    ),
    uncertainty = .liber_execute_uncertainty(
      arguments$fit, arguments$options
    ),
    scm = .liber_execute_scm(arguments$fit, arguments$options),
    comparison = .liber_compare_runs(
      .liber_project_repository(arguments$workspace_path), arguments$project,
      arguments$ids, view = list(result = .liber_result_projection)
    ),
    gof = nm_gof(arguments$fit),
    hmm = nm_hmm_decode(arguments$fit, method = "all"),
    kalman = nm_kalman_decode(arguments$fit, type = "individual"),
    report = nm_report(
      arguments$fit, arguments$file,
      sections = arguments$sections, vpc = arguments$vpc
    ),
    report_design = nm_report_design_render(
      arguments$design,
      nm_workspace(arguments$workspace_path),
      arguments$project,
      directory = arguments$directory,
      name = arguments$name,
      formats = arguments$design$formats
    ),
    ai_context = .liber_project_evidence(
      .liber_project_repository(nm_workspace(arguments$workspace_path)),
      arguments$project,
      selected_run = arguments$selected_run,
      max_runs = arguments$max_runs,
      detail = arguments$detail,
      question = arguments$question, knowledge = .liber_evidence_knowledge()
    ),
    report_ai_context = .liber_report_evidence(
      .liber_project_repository(nm_workspace(arguments$workspace_path)),
      arguments$project,
      arguments$run_ids, knowledge = .liber_evidence_knowledge()
    )
  )
}
