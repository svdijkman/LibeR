# Headless operation execution, independent of Shiny task transport.
.lator_execute_operation <- function(operation, arguments) {
  operation <- match.arg(operation, c("assess", "optimise", "predict"))
  if (!is.list(arguments)) {
    .lator_stop("Background GUI task arguments must be a list.")
  }
  switch(
    operation,
    assess = lator_assess(
      arguments$patient,
      arguments$model,
      arguments$endpoint,
      mode = arguments$mode,
      process_scale = arguments$process_scale,
      covariate_policies = arguments$covariate_policies %||% list(),
      profile_observation_scope =
        arguments$profile_observation_scope %||% "automatic",
      profile_observation_count =
        arguments$profile_observation_count %||% 2L,
      profile_observation_since =
        arguments$profile_observation_since %||% NA_real_,
      workspace = NULL
    ),
    optimise = lator_regimen_optimise(
      arguments$assessment,
      arguments$patient,
      arguments$candidates,
      nsim = arguments$nsim,
      grid_step = arguments$grid_step,
      residual = arguments$residual %||% FALSE
    ),
    predict = stats::setNames(lapply(
      as.character(arguments$candidate_id),
      function(candidate_id) {
        lator_regimen_predict(arguments$regimen, candidate_id)
      }
    ), as.character(arguments$candidate_id))
  )
}
