# Model preview/application use cases; catalogue and control-stream I/O are
# repository ports. Browser messaging is supplied only by the presentation adapter.
.lity_model_selection_service <- function(state, repository, model_catalogue,
                                          notify_browser) {
  handle <- function(action, event) {
    if (action == "model_preview") {
      state$model_candidate <- NULL
      key <- as.character(event$key %||% "")[[1L]]
      records <- model_catalogue$records
      index <- match(key, vapply(records, `[[`, character(1), "key"))
      if (is.na(index)) .lity_stop("Unknown model selection.")
      notify_browser(list(
    selectedKey = key, busy = TRUE, applied = FALSE, error = NULL
      ))
      resolved <- repository$resolve(records[[index]])
      compatibility <- .lity_model_compatibility(state$design, resolved$model)
      detail <- .lity_model_detail(resolved$model, resolved$provenance)
      detail$compatibility <- compatibility
      state$model_candidate <- list(
    key = key, model = resolved$model, provenance = resolved$provenance,
    revision = state$revision, request_id = event$requestId
      )
      notify_browser(list(
    preview = detail, selectedKey = key, busy = FALSE, applied = FALSE,
    error = NULL
      ))
    } else if (action == "model_control_preview") {
      state$model_candidate <- NULL
      path <- repository$control_path(event$path)
      key <- paste0("control:", path)
      notify_browser(list(
    selectedKey = key, busy = TRUE, applied = FALSE, error = NULL
      ))
      parsed <- repository$read_control(path)
      model <- parsed$model %||% parsed
      if (!inherits(model, "nm_model")) {
    .lity_stop("The selected control stream did not produce a valid model.")
      }
      provenance <- list(
    source = "Control stream", label = basename(path),
    path = path, parameter_source = "control-stream values",
    imported_at = .lity_now(), hash = .lity_hash(model)
      )
      detail <- .lity_model_detail(model, provenance)
      detail$compatibility <- .lity_model_compatibility(state$design, model)
      state$model_candidate <- list(
    key = key, model = model, provenance = provenance,
    revision = state$revision, request_id = event$requestId
      )
      notify_browser(list(
    preview = detail, selectedKey = key, busy = FALSE, applied = FALSE,
    error = NULL
      ))
    } else if (action == "model_apply") {
      key <- as.character(event$key %||% "")[[1L]]
      candidate <- state$model_candidate
      if (is.null(candidate) || !identical(candidate$key, key) ||
          !identical(candidate$revision, state$revision) ||
          !identical(candidate$request_id, event$requestId)) {
    .lity_stop("Preview the selected model before applying it.")
      }
      covariates <- event$covariates %||% list()
      state$design <- .lity_apply_model(
    state$design, candidate$model, candidate$provenance, covariates
      )
      state$criterion <- .lity_design_criterion(state$criterion$type, state$design)
      state$evaluation <- state$optimisation <- state$simulation <- NULL
      state$model_candidate <- NULL
      state$revision <- state$revision + 1L
      state$status <- list(
    level = "success",
    text = paste("Selected", .lity_model_name(state$design$model))
      )
      notify_browser(list(
    preview = NULL, selectedKey = "", busy = FALSE, applied = TRUE,
    error = NULL
      ))
    }
    invisible(NULL)
  }
  list(handle = handle)
}
