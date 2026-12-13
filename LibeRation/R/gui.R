.liber_gui_rows <- function(data, limit = Inf) .liber_payload_rows(data, limit)

.liber_gui_matrix_rows <- function(value) {
  if (!is.matrix(value) || !nrow(value) || !ncol(value)) return(list())
  frame <- data.frame(
    Parameter = rownames(value) %||% as.character(seq_len(nrow(value))),
    as.data.frame(value, check.names = FALSE),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  .liber_gui_rows(frame)
}

.liber_gui_covariance <- function(covariance) {
  if (is.null(covariance)) return(list(requested = FALSE, status = "not_requested"))
  status <- as.character(covariance$status %||%
    if (!is.null(covariance$covariance)) "completed" else "failed")
  list(
    requested = TRUE, status = status,
    type = as.character(covariance$type %||% ""),
    error = as.character(covariance$error %||% ""),
    condition = covariance$condition %||% NULL,
    regularization = covariance$regularization %||% NULL,
    min_eigenvalue = if (length(covariance$eigenvalues)) min(covariance$eigenvalues) else NULL,
    max_eigenvalue = if (length(covariance$eigenvalues)) max(covariance$eigenvalues) else NULL,
    samples = covariance$samples %||% NULL,
    actual_samples = covariance$actual_samples %||% NULL,
    sampling = covariance$sampling %||% NULL,
    quadrature_order = covariance$quadrature_order %||% NULL,
    quadrature_level = covariance$quadrature_level %||% NULL,
    quadrature_grid = covariance$quadrature_grid %||% NULL,
    objective_backend = covariance$objective_backend %||% NULL,
    seed = covariance$seed %||% NULL,
    covariance = .liber_gui_matrix_rows(covariance$covariance),
    correlation = .liber_gui_matrix_rows(covariance$correlation)
  )
}

.liber_gui_posterior <- function(fit) {
  if (!inherits(fit, "nm_fit") ||
      !fit$method %in% c("BAYES", "HMC", "NUTS") || is.null(fit$posterior)) {
    return(list(available = FALSE, parameters = list()))
  }
  names <- .nm_parameter_names(fit$theta, fit$sigma, fit$omega)
  population <- fit$posterior$population
  if (is.null(population)) {
    population <- list(
      mean = fit$posterior$mean[names],
      sd = fit$posterior$sd[names],
      quantile = fit$posterior$quantile[, names, drop = FALSE]
    )
    if (!is.null(fit$chain) && nrow(fit$chain) > 1L) {
      population$covariance <- stats::cov(fit$chain[, names, drop = FALSE])
      population$correlation <- stats::cor(fit$chain[, names, drop = FALSE])
    }
  }
  quantile <- population$quantile
  rows <- unname(lapply(seq_along(names), function(index) {
    name <- names[[index]]
    mean <- unname(population$mean[[name]])
    sd <- unname(population$sd[[name]])
    list(
      name = name, mean = mean, posterior_sd = sd,
      posterior_cv = 100 * sd / max(abs(mean), 1e-12),
      median = unname(quantile[2L, name]),
      lower_95 = unname(quantile[1L, name]),
      upper_95 = unname(quantile[3L, name]),
      rhat = unname(population$rhat[[name]] %||% NA_real_),
      ess = unname(population$ess[[name]] %||% NA_real_)
    )
  }))
  list(
    available = TRUE, parameters = rows,
    samples = fit$diagnostics$n_sample %||% if (!is.null(fit$chain)) nrow(fit$chain) else NULL,
    burn = fit$diagnostics$n_burn %||% NULL,
    thin = fit$diagnostics$n_thin %||% NULL,
    outer_acceptance = fit$diagnostics$outer_acceptance %||% NULL,
    eta_acceptance = fit$diagnostics$eta_acceptance %||% NULL,
    divergences = fit$diagnostics$divergences %||% NULL,
    mean_acceptance = fit$diagnostics$mean_acceptance %||% NULL,
    max_depth_hits = fit$diagnostics$max_depth_hits %||% NULL,
    covariance = .liber_gui_matrix_rows(population$covariance),
    correlation = .liber_gui_matrix_rows(population$correlation)
  )
}

.liber_gui_nonparametric <- function(fit) {
  distribution <- fit$nonparametric
  if (!inherits(fit, "nm_fit") || is.null(distribution) ||
      !fit$method %in% c("NPML", "NPAG")) {
    return(list(available = FALSE, supports = list()))
  }
  supports <- as.data.frame(distribution$supports, stringsAsFactors = FALSE)
  supports <- data.frame(
    support = seq_len(nrow(supports)), weight = distribution$weights,
    supports, check.names = FALSE
  )
  list(
    available = TRUE, supports = .liber_gui_rows(supports),
    support_count = nrow(supports),
    log_likelihood = distribution$log_likelihood,
    interpretation = distribution$interpretation %||% ""
  )
}

.liber_gui_model <- function(model, output_catalog = NULL) {
  if (is.null(model)) {
    return(list(
      loaded = FALSE, name = "Untitled model", advan = "--", trans = "--",
      solver = "auto", language = "R", pred = "# Define a model to begin",
      error = "Y = F", des = "", alg = "", compartments = list(), flows = list(),
      theta = list(), omega = list(), sigma = list(), n_theta = 0L,
      n_eta = 0L, n_sigma = 0L, n_state = 0L, input = character(),
      output = character(), outputs = list(),
      diagram = list(available = FALSE, graph = NULL, code_changed = FALSE)
    ))
  }
  if (inherits(model, "NMEngine")) model <- model$model
  if (!inherits(model, "nm_model")) .nm_stop("`model` must be an nm_model or NMEngine.")
  compartments <- model$GRAPH$compartments %||% data.frame()
  output_catalog <- output_catalog %||% nm_model_outputs(model)
  diagram <- nm_model_diagram_get(model)
  diagram_payload <- if (is.null(diagram)) {
    list(available = FALSE, graph = NULL, code_changed = FALSE)
  } else {
    generated <- diagram$generated %||% list()
    list(
      available = TRUE,
      graph = list(
        schema = diagram$schema, version = diagram$version,
        title = diagram$title, advan = diagram$advan,
        residual = diagram$residual, covariates = diagram$covariates,
        compartments = .liber_gui_rows(diagram$compartments),
        flows = .liber_gui_rows(diagram$flows),
        parameters = .liber_gui_rows(diagram$parameters),
        generated = generated
      ),
      code_changed = nzchar(as.character(generated$DES %||% "")) &&
        !identical(trimws(model$DES), trimws(as.character(generated$DES)))
    )
  }
  list(
    loaded = TRUE,
    name = attr(model, "name", exact = TRUE) %||% paste0("ADVAN", model$ADVAN, " model"),
    advan = model$ADVAN,
    trans = model$TRANS,
    solver = model$SOLVER,
    language = model$LANGUAGE,
    input = model$INPUT,
    output = model$OUTPUT %||% character(),
    outputs = .liber_gui_rows(output_catalog),
    n_state = model$n_state,
    dose_cmp = model$DOSECMP,
    obs_cmp = model$OBSCMP,
    pred_mode = model$PRED_MODE %||% "pk",
    pk_source = model$PK_SOURCE %||%
      if ((model$PRED_MODE %||% "pk") %in% c("pk", "pk_pred")) model$PRED else "",
    pred_source = model$PRED_SOURCE %||%
      if (identical(model$PRED_MODE %||% "pk", "pred")) model$PRED else "",
    pred = model$PRED,
    error = model$ERROR,
    des = model$DES,
    alg = model$ALG %||% "",
    experimental = if (isTRUE(model$EXPERIMENTAL$enabled)) list(
      enabled = TRUE, strict = isTRUE(model$EXPERIMENTAL$strict),
      label = model$EXPERIMENTAL$label %||% "",
      features = unname(model$EXPERIMENTAL$features %||% character())
    ) else NULL,
    dde = if (is.null(model$DDE_CONFIG)) NULL else list(
      step = model$DDE_CONFIG$step, interpolation = model$DDE_CONFIG$interpolation,
      lag_count = length(model$DDE_CONFIG$lags),
      delays = unname(vapply(model$DDE_CONFIG$lags, `[[`, character(1), "delay"))
    ),
    dae = if (is.null(model$DAE_CONFIG)) NULL else list(
      variables = unname(model$DAE_CONFIG$variables),
      tolerance = model$DAE_CONFIG$tolerance, maxit = model$DAE_CONFIG$maxit,
      sparse = !is.null(model$DAE_CONFIG$sparsity)
    ),
    components = unname(lapply(model$COMPONENTS %||% list(), function(value) list(
      name = value$name, type = value$type, scope = value$scope %||% "pred",
      outputs = unname(value$outputs), hash = value$hash
    ))),
    qsp = if (is.null(model$QSP_SYSTEM)) NULL else list(
      species = unname(model$QSP_SYSTEM$species),
      reactions = ncol(model$QSP_SYSTEM$stoichiometry)
    ),
    compartments = if (nrow(compartments)) {
      lapply(seq_len(nrow(compartments)), function(i) list(
        id = compartments$id[[i]], name = compartments$name[[i]]
      ))
    } else list(),
    flows = if (inherits(model$GRAPH, "nm_matrix_model") && nrow(model$GRAPH$flows)) {
      lapply(seq_len(nrow(model$GRAPH$flows)), function(i) as.list(model$GRAPH$flows[i, , drop = FALSE]))
    } else list(),
    theta = lapply(seq_len(nrow(model$THETAS)), function(i) as.list(model$THETAS[i, , drop = FALSE])),
    omega = lapply(seq_len(nrow(model$OMEGAS)), function(i) as.list(model$OMEGAS[i, , drop = FALSE])),
    sigma = lapply(seq_len(nrow(model$SIGMAS)), function(i) as.list(model$SIGMAS[i, , drop = FALSE])),
    omega_structure = model$LIK_CONFIG$omega %||% "diagonal",
    likelihood_type = model$LIK_CONFIG$error %||% model$ERROR_TYPE %||% "none",
    outcomes = if (is.null(model$OUTCOMES)) list() else lapply(model$OUTCOMES, function(value) list(
      name = value$name, family = value$family, dvid = value$dvid,
      prediction = value$prediction,
      categories = unname(value$categories %||% numeric()),
      generated_error = isTRUE(model$outcome_error_generated)
    )),
    hmm = if (is.null(model$HMM_CONFIG)) NULL else list(
      states = unname((attr(model$HMM_CONFIG, "semi_markov", exact = TRUE) %||%
        list(states = model$HMM_CONFIG$states))$states),
      model_type = if (inherits(model$HMM_CONFIG, "nm_factorial_hmm_config")) {
        "factorial hidden Markov"
      } else if (inherits(model$HMM_CONFIG, "nm_hsmm_config")) {
        "hidden semi-Markov"
      } else if (identical(model$HMM_CONFIG$transition_type %||% "discrete", "continuous")) {
        "continuous-time hidden Markov"
      } else "hidden Markov",
      transition_type = model$HMM_CONFIG$transition_type %||% "discrete",
      initial_scale = model$HMM_CONFIG$initial_scale,
      transition_scale = model$HMM_CONFIG$transition_scale,
      rate_scale = model$HMM_CONFIG$rate_scale,
      emission_scale = model$HMM_CONFIG$emission_scale,
      by_dvid = isTRUE(model$HMM_CONFIG$by_dvid)
    ),
    kalman = if (is.null(model$KALMAN_CONFIG)) NULL else list(
      states = unname(model$KALMAN_CONFIG$states),
      baseline = model$KALMAN_CONFIG$baseline,
      by_dvid = isTRUE(model$KALMAN_CONFIG$by_dvid),
      filter = model$KALMAN_CONFIG$filter %||% "linear",
      dynamics = model$KALMAN_CONFIG$dynamics %||% "discrete",
      model_type = if (inherits(model$KALMAN_CONFIG, "nm_switching_state_space_config")) {
        "switching state-space"
      } else "state-space",
      regimes = unname(model$KALMAN_CONFIG$switching$regimes %||% character())
    ),
    random_effects = if (is.null(model$RE_CONFIG)) NULL else list(
      cluster = model$RE_CONFIG$cluster %||% "auto",
      blocks = unname(lapply(model$RE_CONFIG$blocks, function(block) list(
        name = block$name, column = block$column, etas = unname(block$etas)
      )))
    ),
    priors = .liber_gui_rows(model$LIK_CONFIG$priors %||% data.frame()),
    n_theta = nrow(model$THETAS),
    n_eta = model$n_eta,
    n_sigma = nrow(model$SIGMAS),
    diagram = diagram_payload
  )
}

.liber_gui_data <- function(data, include_rows = TRUE, run_output = NULL) {
  if (is.null(data)) {
    return(list(loaded = FALSE, records = 0L, subjects = 0L, observations = 0L,
                columns = character(), numeric_columns = character(),
                categorical_columns = character(), preview = list(),
                preview_all = list(), plot_rows = list(), issues = list(),
                payload_loaded = FALSE))
  }
  data <- if (inherits(data, "nm_dataset")) data else nm_dataset(data)
  frame <- as.data.frame(data)
  if (isTRUE(include_rows) && !is.null(run_output)) {
    run_output <- as.data.frame(run_output, stringsAsFactors = FALSE)
    output_names <- setdiff(names(run_output), c(".ROW", names(frame)))
    if (length(output_names)) {
      rows <- if (".ROW" %in% names(run_output)) {
        suppressWarnings(as.integer(run_output$.ROW))
      } else if (nrow(run_output) == nrow(frame)) {
        seq_len(nrow(frame))
      } else integer()
      valid <- is.finite(rows) & rows >= 1L & rows <= nrow(frame)
      for (name in output_names) {
        value <- rep(NA, nrow(frame))
        value[rows[valid]] <- run_output[[name]][valid]
        frame[[name]] <- value
      }
    }
  }
  visible <- setdiff(names(frame), grep("^\\.", names(frame), value = TRUE))
  plot_frame <- frame[, visible, drop = FALSE]
  numeric_columns <- visible[vapply(plot_frame, is.numeric, logical(1))]
  simulation_parameters <- attr(data, "simulation_parameters", exact = TRUE)
  if (is.list(simulation_parameters)) {
    for (name in intersect(c("theta", "omega", "sigma"), names(simulation_parameters))) {
      simulation_parameters[[name]] <- as.list(simulation_parameters[[name]])
    }
  }
  list(
    loaded = TRUE,
    name = attr(data, "name", exact = TRUE) %||% "Current dataset",
    records = nrow(data),
    subjects = length(unique(data$.ID_INDEX)),
    observations = sum(data$EVID == 0L & data$MDV == 0L),
    columns = visible,
    numeric_columns = numeric_columns,
    categorical_columns = setdiff(visible, numeric_columns),
    simulation_parameters = simulation_parameters,
    preview = if (isTRUE(include_rows)) .liber_gui_rows(plot_frame, 12L) else list(),
    preview_all = if (isTRUE(include_rows)) .liber_gui_rows(plot_frame, 100L) else list(),
    plot_rows = if (isTRUE(include_rows)) .liber_gui_rows(plot_frame, 5000L) else list(),
    payload_loaded = isTRUE(include_rows),
    issues = list()
  )
}

.liber_client_settings_path <- function(workspace) {
  file.path(.nm_workspace_path(workspace), ".liberation", "client-settings.rds")
}

.liber_job_context_needs_reconciliation <- function(context, queue_id = NULL) {
  if (!is.list(context)) return(FALSE)
  if (!is.null(queue_id) &&
      !identical(as.character(context$queue_id %||% ""),
                 as.character(queue_id))) return(FALSE)
  status <- as.character(context$status %||% "queued")
  if (status %in% c("submitting", "queued", "running")) return(TRUE)
  identical(status, "completed") &&
    !nzchar(as.character(context$run_id %||% "")) &&
    nzchar(as.character(context$project %||% "")) &&
    nzchar(as.character(context$version %||% ""))
}

.liber_ai_default_help_model <- function() {
  "Qwen2.5-Coder-3B-Instruct-q4f16_1-MLC"
}

.liber_ai_default_report_model <- function() {
  "Qwen2.5-7B-Instruct-q4f16_1-MLC"
}

.liber_ai_default_model <- function() {
  .liber_ai_default_help_model()
}

.liber_ai_context_setting <- function(value, default = "auto") {
  value <- as.character(value %||% default)[[1L]]
  if (identical(tolower(value), "auto")) return("auto")
  numeric_value <- suppressWarnings(as.integer(value))
  if (is.na(numeric_value) || numeric_value < 1024L || numeric_value > 16384L) {
    return(default)
  }
  as.character(numeric_value)
}

.liber_ai_models <- function() {
  list(
    list(
      id = "SmolLM2-360M-Instruct-q4f16_1-MLC",
      label = "SmolLM2 360M - quickest (~0.4 GB)", tier = "minimal",
      vram_mb = 376L,
      description = "Very fast, but only suitable for simple workflow questions."
    ),
    list(
      id = "Qwen2.5-0.5B-Instruct-q4f16_1-MLC",
      label = "Qwen 2.5 0.5B - quick (~0.9 GB)", tier = "minimal",
      vram_mb = 945L,
      description = "Low-memory option; factual reliability is limited."
    ),
    list(
      id = "Llama-3.2-1B-Instruct-q4f16_1-MLC",
      label = "Llama 3.2 1B - light (~0.9 GB)", tier = "light",
      vram_mb = 879L,
      description = "A lightweight general assistant for short questions."
    ),
    list(
      id = "Qwen2.5-1.5B-Instruct-q4f16_1-MLC",
      label = "Qwen 2.5 1.5B - light (~1.6 GB)", tier = "light",
      vram_mb = 1630L,
      description = "Better instruction following than the minimal models."
    ),
    list(
      id = "SmolLM2-1.7B-Instruct-q4f16_1-MLC",
      label = "SmolLM2 1.7B - legacy (~1.8 GB)", tier = "light",
      vram_mb = 1774L,
      description = "Original LibeRation default; fast, but more prone to unsupported claims."
    ),
    list(
      id = "gemma-2-2b-it-q4f16_1-MLC",
      label = "Gemma 2 2B - balanced (~1.9 GB)", tier = "balanced",
      vram_mb = 1895L,
      description = "Compact general-purpose alternative."
    ),
    list(
      id = "Qwen2.5-3B-Instruct-q4f16_1-MLC",
      label = "Qwen 2.5 3B - balanced (~2.5 GB)", tier = "balanced",
      vram_mb = 2505L,
      description = "Recommended balance of reliability, speed, and memory use."
    ),
    list(
      id = "Qwen2.5-Coder-3B-Instruct-q4f16_1-MLC",
      label = "Qwen 2.5 Coder 3B - recommended for Help (~2.5 GB)", tier = "recommended",
      vram_mb = 2505L,
      description = "Prefer for model-code and syntax questions."
    ),
    list(
      id = "Llama-3.2-3B-Instruct-q4f16_1-MLC",
      label = "Llama 3.2 3B - balanced (~2.3 GB)", tier = "balanced",
      vram_mb = 2264L,
      description = "Strong compact general assistant and alternative to Qwen 3B."
    ),
    list(
      id = "Qwen2.5-7B-Instruct-q4f16_1-MLC",
      label = "Qwen 2.5 7B - recommended for Reports (~5.1 GB)", tier = "quality",
      vram_mb = 5107L,
      description = "Best practical quality option when the GPU has sufficient free memory."
    ),
    list(
      id = "Llama-3.1-8B-Instruct-q4f16_1-MLC-1k",
      label = "Llama 3.1 8B - higher quality, 1K context (~4.6 GB)", tier = "quality",
      vram_mb = 4598L,
      description = "Higher-capacity model with a shorter context window."
    ),
    list(
      id = "gemma-2-9b-it-q4f16_1-MLC",
      label = "Gemma 2 9B - largest (~6.4 GB)", tier = "large",
      vram_mb = 6422L,
      description = "Largest option; requires substantial free GPU memory and loads more slowly."
    )
  )
}

.liber_client_settings_read <- function(workspace) {
  path <- .liber_client_settings_path(workspace)
  defaults <- list(version = 9L, selected_queue = "local", remotes = list(),
                   pending_jobs = list(), ai = list(
                     activated = FALSE, consented = FALSE,
                     backend = "webllm",
                     help_model = .liber_ai_default_help_model(),
                     report_model = .liber_ai_default_report_model(),
                     help_context = "auto", report_context = "auto",
                     ollama_url = .liber_ollama_default_url(),
                     ollama_help_model = "",
                     ollama_report_model = "same_as_help",
                     model = .liber_ai_default_help_model()
                   ))
  if (!file.exists(path)) return(defaults)
  value <- tryCatch(readRDS(path), error = function(error) NULL)
  if (!is.list(value)) return(defaults)
  remotes <- value$remotes
  if (!is.list(remotes)) remotes <- list()
  remotes <- Filter(function(item) {
    if (!is.list(item)) return(FALSE)
    mode <- as.character(item$connection_mode %||% "direct")[[1L]]
    if (mode %in% c("ssh_tunnel", "ssh_scheduler")) {
      ssh <- if (identical(mode, "ssh_scheduler")) item$scheduler$ssh else item$ssh
      return(
        is.list(ssh) && length(ssh$host) == 1L && !is.na(ssh$host) &&
          nzchar(ssh$host) && length(ssh$user) == 1L && !is.na(ssh$user) &&
          nzchar(ssh$user) && (!identical(mode, "ssh_scheduler") ||
            (is.list(item$scheduler) &&
             as.character(item$scheduler$backend %||% "") %in% c("slurm", "grid_engine") &&
             grepl("^[a-fA-F0-9]{64}$", as.character(item$scheduler$storage_key %||% ""))))
      )
    }
    length(item$url) == 1L && !is.na(item$url) && nzchar(item$url)
  }, remotes)
  pending_jobs <- value$pending_jobs
  if (!is.list(pending_jobs)) pending_jobs <- list()
  pending_jobs <- Filter(function(item) {
    if (!is.list(item) || length(item$queue_id) != 1L ||
        is.na(item$queue_id) || !nzchar(item$queue_id)) return(FALSE)
    job_id <- as.character(item$job_id %||% "")
    submission_key <- as.character(item$submission_key %||% "")
    (length(job_id) == 1L && !is.na(job_id) && nzchar(job_id)) ||
      (identical(as.character(item$status %||% ""), "submitting") &&
       length(submission_key) == 1L && !is.na(submission_key) &&
       grepl("^liberation-[a-f0-9]{64}$", submission_key))
  }, pending_jobs)
  ai <- value$ai
  if (!is.list(ai)) ai <- defaults$ai
  legacy_model <- as.character(ai$model %||% "")[[1L]]
  help_model <- as.character(ai$help_model %||% legacy_model %||%
    defaults$ai$help_model)[[1L]]
  if (!nzchar(help_model)) help_model <- defaults$ai$help_model
  report_model <- as.character(ai$report_model %||%
    defaults$ai$report_model)[[1L]]
  if (!nzchar(report_model)) report_model <- defaults$ai$report_model
  help_context <- .liber_ai_context_setting(
    ai$help_context, defaults$ai$help_context
  )
  report_context <- .liber_ai_context_setting(
    ai$report_context, defaults$ai$report_context
  )
  ollama_url <- tryCatch(
    .liber_ollama_url(ai$ollama_url %||% defaults$ai$ollama_url),
    error = function(error) defaults$ai$ollama_url
  )
  list(
    version = 9L,
    selected_queue = as.character(value$selected_queue %||% "local")[[1L]],
    remotes = remotes, pending_jobs = pending_jobs,
    ai = list(
      activated = isTRUE(ai$activated), consented = isTRUE(ai$consented),
      backend = .liber_ai_backend_setting(ai$backend),
      help_model = help_model, report_model = report_model,
      help_context = help_context, report_context = report_context,
      ollama_url = ollama_url,
      ollama_help_model = .liber_ollama_model_setting(ai$ollama_help_model),
      ollama_report_model = .liber_ollama_model_setting(
        ai$ollama_report_model, "same_as_help"
      ),
      model = help_model
    )
  )
}

.liber_client_settings_write <- function(workspace, selected_queue = "local",
                                         remotes = list(), pending_jobs = list(),
                                         ai = list()) {
  path <- .liber_client_settings_path(workspace)
  .nm_workspace_atomic_save(
    list(version = 9L, selected_queue = as.character(selected_queue)[[1L]],
         remotes = remotes, pending_jobs = pending_jobs,
         ai = list(
           activated = isTRUE(ai$activated), consented = isTRUE(ai$consented),
           backend = .liber_ai_backend_setting(ai$backend),
           help_model = as.character(ai$help_model %||% ai$model %||%
             .liber_ai_default_help_model())[[1L]],
           report_model = as.character(ai$report_model %||%
             .liber_ai_default_report_model())[[1L]],
           help_context = .liber_ai_context_setting(ai$help_context),
           report_context = .liber_ai_context_setting(ai$report_context),
           ollama_url = .liber_ollama_url(
             ai$ollama_url %||% .liber_ollama_default_url()
           ),
           ollama_help_model = .liber_ollama_model_setting(
             ai$ollama_help_model
           ),
           ollama_report_model = .liber_ollama_model_setting(
             ai$ollama_report_model, "same_as_help"
           ),
           model = as.character(ai$help_model %||% ai$model %||%
             .liber_ai_default_help_model())[[1L]]
         )),
    path
  )
  try(Sys.chmod(path, mode = "0600"), silent = TRUE)
  invisible(path)
}

.liber_default_workspace <- function() {
  .liber_shared_user_root("workspace")
}

.liber_gui_library <- function() {
  if (!requireNamespace("LibeRary", quietly = TRUE)) {
    return(list(available = FALSE, entries = list(),
                message = "Install LibeRary to browse and import pharmacometric models."))
  }
  tryCatch({
    root <- LibeRary::library_catalog_root()
    entries <- LibeRary::library_list(root = root)
    list(available = TRUE, root = root, entries = .liber_gui_rows(entries),
         ingest_available = TRUE, message = if (nrow(entries)) "" else "The catalogue is empty.")
  }, error = function(error) list(available = FALSE, entries = list(),
                                  message = conditionMessage(error)))
}

.liber_gui_duration <- function(seconds) {
  seconds <- suppressWarnings(as.numeric(seconds))
  if (length(seconds) != 1L || is.na(seconds) || !is.finite(seconds) || seconds < 0) {
    return("")
  }
  if (seconds < 1) return(sprintf("%.3f seconds", seconds))
  if (seconds < 60) return(sprintf("%.2f seconds", seconds))
  hours <- floor(seconds / 3600)
  minutes <- floor((seconds %% 3600) / 60)
  remainder <- seconds %% 60
  if (hours > 0) {
    return(sprintf("%d h %02d min %04.1f s", hours, minutes, remainder))
  }
  sprintf("%d min %04.1f s", minutes, remainder)
}

.liber_gui_workspace <- function(workspace = NULL, current = NULL, version = NULL,
                                 run = NULL, pending_jobs = list(), jobs = NULL,
                                 queue_id = "local") {
  if (is.null(workspace)) {
    return(list(enabled = FALSE, current = NULL, current_version = NULL,
                current_snapshot = NULL, current_run = NULL,
                current_result_type = NULL, projects = list(), versions = list()))
  }
  workspace <- if (inherits(workspace, "nm_workspace")) workspace else nm_workspace(workspace)
  projects <- nm_project_list(workspace)
  records <- if (is.null(current)) data.frame() else nm_project_list(workspace, current)
  versions <- if (nrow(records)) records[records$entry_type == "version", , drop = FALSE] else records
  if (nrow(versions)) versions$version <- rev(seq_len(nrow(versions)))
  jobs <- as.data.frame(jobs %||% data.frame(), stringsAsFactors = FALSE)
  version_rows <- if (!nrow(versions)) list() else unname(lapply(seq_len(nrow(versions)), function(index) {
    item <- as.list(versions[index, , drop = FALSE])
    children <- records[
      records$entry_type == "run" & records$parent_id == versions$id[[index]], , drop = FALSE
    ]
    if (nrow(children)) children <- children[order(children$run_number), , drop = FALSE]
    item$runs <- .liber_gui_rows(children)
    pending <- Filter(function(context) {
      is.list(context) && identical(as.character(context$project %||% ""), as.character(current)) &&
        identical(as.character(context$version %||% ""), as.character(versions$id[[index]])) &&
        !nzchar(as.character(context$run_id %||% ""))
    }, pending_jobs %||% list())
    if (length(pending)) {
      virtual <- unname(lapply(pending, function(context) {
        status <- as.character(context$status %||% "queued")
        visible_job_id <- as.character(context$job_id %||% "")
        if (!nzchar(visible_job_id)) {
          visible_job_id <- as.character(context$submission_key %||% "")
        }
        if (identical(as.character(context$queue_id), as.character(queue_id)) &&
            nrow(jobs) && all(c("id", "status") %in% names(jobs))) {
          match <- which(as.character(jobs$id) == visible_job_id)
          if (length(match)) status <- as.character(jobs$status[[match[[1L]]]])
        }
        list(
          id = paste0("queue:", context$queue_id, ":", visible_job_id),
          label = as.character(context$label %||% "Queued model run"),
          result_type = if (identical(context$type, "simulate")) "simulation" else "estimation",
          method = as.character(context$method %||% context$type %||% "job"),
          queued_job = TRUE, job_id = visible_job_id,
          queue_id = as.character(context$queue_id), job_status = status,
          run_number = NULL
        )
      }))
      item$runs <- c(item$runs, virtual)
    }
    item
  }))
  selected <- if (!is.null(run) && nrow(records)) {
    records[records$id == run & records$entry_type == "run", , drop = FALSE]
  } else records[0L, , drop = FALSE]
  list(
    enabled = TRUE, path = workspace$path, current = current,
    current_version = version, current_snapshot = version, current_run = run,
    current_result_type = if (nrow(selected)) selected$result_type[[1L]] else NULL,
    projects = .liber_gui_rows(projects), versions = version_rows
  )
}

.liber_gui_parameter_values <- function(fit) .liber_fit_parameter_values(fit)

.liber_gui_fit <- function(fit, include_gof = TRUE, gof = NULL) {
  if (!inherits(fit, "nm_fit")) {
    return(list(available = FALSE, parameters = list(), gof = list(),
                gof_loaded = FALSE, run_info = list()))
  }
  etab <- nm_etab(fit)
  parameters <- .liber_gui_parameter_values(fit)
  covariance <- fit$covariance
  posterior <- .liber_gui_posterior(fit)
  nonparametric <- .liber_gui_nonparametric(fit)
  parameter_rows <- unname(lapply(seq_along(parameters), function(i) {
    name <- names(parameters)[[i]]
    row <- list(name = name, value = unname(parameters[[i]]))
    if (!is.null(covariance$se) && name %in% names(covariance$se)) {
      row$se <- unname(covariance$se[[name]])
      row$rse <- unname(covariance$rse[[name]])
    }
    if (isTRUE(posterior$available)) {
      posterior_names <- vapply(posterior$parameters, `[[`, character(1), "name")
      posterior_index <- match(name, posterior_names)
      if (!is.na(posterior_index)) {
        posterior_row <- posterior$parameters[[posterior_index]]
        row$posterior_sd <- posterior_row$posterior_sd
        row$posterior_cv <- posterior_row$posterior_cv
        row$median <- posterior_row$median
        row$lower_95 <- posterior_row$lower_95
        row$upper_95 <- posterior_row$upper_95
      }
    }
    row
  }))
  if (isTRUE(include_gof) && is.null(gof)) gof <- nm_gof(fit)
  if (!isTRUE(include_gof)) gof <- NULL
  timing <- fit$timing %||% list()
  iterations <- suppressWarnings(as.integer(fit$iterations %||% NA_integer_))
  if (!length(iterations) || is.na(iterations)) {
    iterations <- suppressWarnings(as.integer(fit$evaluations[["gradient"]] %||% NA_integer_))
  }
  if (!length(iterations) || is.na(iterations)) {
    iterations <- suppressWarnings(as.integer(fit$evaluations[["function"]] %||% NA_integer_))
  }
  objective_evaluations <- suppressWarnings(as.integer(
    fit$objective_evaluations %||% fit$evaluations[["function"]] %||% NA_integer_
  ))
  mu_specialization <- fit$diagnostics$mu_specialization %||% NULL
  mu_status <- if (is.null(mu_specialization)) {
    ""
  } else if (!isTRUE(mu_specialization$enabled)) {
    "Disabled"
  } else if (fit$method == "SAEM" &&
             (mu_specialization$closed_form_updates %||% 0L) > 0L) {
    paste0(
      "GLS M-step (", mu_specialization$closed_form_updates,
      " update", if (mu_specialization$closed_form_updates == 1L) "" else "s",
      ")"
    )
  } else if (fit$method == "IMP" &&
             (mu_specialization$recentered_mode_starts %||% 0L) > 0L) {
    paste0(
      "MU-preserving mode starts (",
      mu_specialization$recentered_mode_starts, ")"
    )
  } else if (fit$method == "BAYES" &&
             (mu_specialization$attempted_blocks %||% 0L) > 0L) {
    paste0(
      "Metropolis-corrected MU blocks (",
      mu_specialization$accepted_blocks %||% 0L, "/",
      mu_specialization$attempted_blocks, " accepted)"
    )
  } else {
    paste0("Fallback: ", mu_specialization$runtime_reason %||%
             mu_specialization$reason %||% "ordinary estimator path")
  }
  list(
    available = TRUE, method = .nm_fit_method_label(fit), final_method = fit$method,
    method_sequence = as.character(fit$method_sequence %||% fit$method),
    objective = fit$objective,
    convergence = fit$convergence,
    parameters = parameter_rows,
    covariance = .liber_gui_covariance(covariance),
    posterior = posterior,
    nonparametric = nonparametric,
    shrinkage = unname(lapply(seq_along(etab$shrinkage), function(i) {
      list(name = names(etab$shrinkage)[[i]], value = etab$shrinkage[[i]])
    })),
    gof = if (is.null(gof)) list() else .liber_gui_rows(gof, 5000L),
    gof_loaded = !is.null(gof),
    run_info = list(
      `Execution engine` = switch(
        fit$execution_engine %||% "liber",
        liber = "LibeR", nonmem = "NONMEM via PsN", nlmixr2 = "nlmixr2",
        as.character(fit$execution_engine)
      ),
      `Numerical policy` = switch(
        fit$numerical_mode %||% fit$diagnostics$numerical_mode %||%
          fit$model$NUMERICAL_MODE %||% "nonmem_compatibility",
        nonmem_compatibility = "NONMEM compatibility",
        liber_optimized = "LibeR optimised",
        as.character(fit$numerical_mode %||% "")
      ),
      Method = fit$method, Objective = fit$objective,
      `Estimator implementation` = fit$diagnostics$estimator_identity %||%
        fit$diagnostics$nonparametric$estimator_identity %||% "",
      `Convergence code` = fit$convergence,
      `Objective backend` = fit$diagnostics$optimizer$objective_backend %||%
        fit$diagnostics$optimizer$backend %||% "",
      `Population gradient` = fit$diagnostics$population_gradient %||%
        fit$diagnostics$optimizer$population_gradient %||% "",
      `Population gradient class` = {
        description <- fit$diagnostics$population_gradient %||%
          fit$diagnostics$optimizer$population_gradient %||% ""
        fallbacks <- fit$diagnostics$optimizer$gradient_fallbacks %||% 0L
        if (fallbacks > 0L) "Finite-difference fallback used"
        else if (grepl(
          "omitted|finite common-random|finite adaptive-grid|derivative-free",
          description, ignore.case = TRUE
        )) "Score-incomplete or finite-grid derivative"
        else if (grepl("exact|CppAD", description, ignore.case = TRUE)) {
          "CppAD-derived on the recorded smooth path"
        } else "Estimator-specific; inspect description"
      },
      `Finite-difference gradient fallbacks` =
        fit$diagnostics$optimizer$gradient_fallbacks %||% 0L,
      `Iterations to convergence` = if (length(iterations) && !is.na(iterations)) iterations else "",
      `Objective evaluations` = if (length(objective_evaluations) &&
        !is.na(objective_evaluations)) objective_evaluations else "",
      `GQ grid` = if (fit$method == "GQ")
        as.character(fit$diagnostics$quadrature_grid %||% "tensor") else "",
      `GQ order / level` = if (fit$method == "GQ") {
        if (identical(fit$diagnostics$quadrature_grid, "smolyak")) {
          paste("level", fit$diagnostics$quadrature_level %||% "")
        } else paste("order", fit$diagnostics$quadrature_order %||% "")
      } else "",
      `GQ points per subject` = if (fit$method == "GQ")
        fit$diagnostics$quadrature_points %||% "" else "",
      `GQ minimum cancellation ratio` = if (fit$method == "GQ" &&
        length(fit$diagnostics$quadrature_cancellation_ratio)) {
        ratios <- fit$diagnostics$quadrature_cancellation_ratio
        if (any(is.finite(ratios))) min(ratios[is.finite(ratios)]) else ""
      } else "",
      `NUTS trajectory policy` = if (fit$method == "NUTS") {
        paste(
          fit$diagnostics$nuts$variant_resolved %||% "",
          fit$diagnostics$nuts$trajectory_sampling %||% ""
        )
      } else "",
      `HMC metric` = if (fit$method %in% c("HMC", "NUTS")) {
        fit$diagnostics$nuts$metric_resolved %||%
          fit$diagnostics$chain[[1L]]$metric %||% "diagonal"
      } else "",
      `Minimum E-BFMI` = if (fit$method %in% c("HMC", "NUTS") &&
          length(fit$diagnostics$ebfmi)) {
        values <- fit$diagnostics$ebfmi
        if (any(is.finite(values))) min(values[is.finite(values)]) else ""
      } else "",
      `Low E-BFMI chains (< 0.3)` = if (fit$method %in% c("HMC", "NUTS") &&
          length(fit$diagnostics$low_ebfmi_chains)) {
        paste(fit$diagnostics$low_ebfmi_chains, collapse = ", ")
      } else "",
      `Nonparametric weight solver` = if (fit$method %in% c("NPML", "NPAG")) {
        fit$diagnostics$nonparametric$weight_solver %||% ""
      } else "",
      `SAEM retained Q support` = if (fit$method == "SAEM") {
        fit$diagnostics$stochastic_approximation$retained_latent_support %||% ""
      } else "",
      `MU estimator specialization` = mu_status,
      `Model fit time` = .liber_gui_duration(timing$model_fit_seconds),
      `Covariance step` = if (is.null(covariance)) "Not requested" else
        if (identical(covariance$status, "failed")) "Failed" else "Completed",
      `Covariance method` = if (is.null(covariance)) "" else
        toupper(as.character(covariance$type %||% "")),
      `Covariance bread source` = if (is.null(covariance)) "" else
        as.character(covariance$bread_source %||% ""),
      `Covariance bread exact` = if (is.null(covariance)) "" else
        isTRUE(covariance$bread_exact),
      `Covariance integration` = if (is.null(covariance)) "" else
        as.character(covariance$sampling %||% ""),
      `Covariance integration points` = if (is.null(covariance)) "" else
        covariance$actual_samples %||% "",
      `Covariance step time` = if (is.null(covariance)) "" else
        .liber_gui_duration(timing$covariance_seconds),
      `Total estimation time` = .liber_gui_duration(timing$total_seconds),
      `Posterior samples` = if (isTRUE(posterior$available)) posterior$samples else "",
      `Nonparametric support points` = if (isTRUE(nonparametric$available))
        nonparametric$support_count else "",
      Subjects = length(unique(fit$data$.ID_INDEX)), Records = nrow(fit$data),
      ADVAN = fit$model$ADVAN, TRANS = fit$model$TRANS,
      Solver = fit$model$SOLVER, Language = fit$model$LANGUAGE
    )
  )
}

# Compatibility adapters: callers keep the original workspace signatures.
.liber_gui_ai_context <- function(workspace, project, selected_run = NULL,
                                  max_runs = 20L, max_parameters = 24L,
                                  detail = c("results", "index"), run_ids = NULL,
                                  question = NULL) {
  .liber_project_evidence(.liber_project_repository(workspace), project,
    selected_run, max_runs, max_parameters, detail, run_ids, question,
    knowledge = .liber_evidence_knowledge())
}

.liber_gui_report_ai_context <- function(workspace, project, run_ids,
                                         max_parameters = 48L) {
  .liber_report_evidence(.liber_project_repository(workspace), project,
                        run_ids, max_parameters,
                        knowledge = .liber_evidence_knowledge())
}

.liber_gui_report <- function(report) {
  if (inherits(report, "nm_report_bundle")) {
    return(list(docx = report$docx, pdf = report$pdf, json = report$json,
                design_id = report$design$id %||% NULL))
  }
  if (!inherits(report, "nm_report")) return(NULL)
  list(docx = NULL, pdf = report$pdf, json = report$json)
}

.liber_gui_result <- function(result) .liber_result_projection(result)

.liber_gui_diagnostics <- function(diagnostics = list(), payload = names(diagnostics)) {
  diagnostics <- diagnostics %||% list()
  types <- c("vpc", "npc", "npde", "vpc_categorical", "vpc_count", "vpc_tte",
             "vpc_competing",
             "vpc_recurrent",
             "bootstrap", "profile", "sir", "ppc", "waic", "psis_loo",
             "scm")
  payload <- intersect(as.character(payload %||% character()), types)
  list(
    available = stats::setNames(lapply(types, function(name) !is.null(diagnostics[[name]])), types),
    vpc = if (is.null(diagnostics$vpc) || !"vpc" %in% payload) NULL else .liber_gui_result(diagnostics$vpc),
    npc = if (is.null(diagnostics$npc) || !"npc" %in% payload) NULL else .liber_gui_result(diagnostics$npc),
    npde = if (is.null(diagnostics$npde) || !"npde" %in% payload) NULL else .liber_gui_result(diagnostics$npde),
    vpc_categorical = if (is.null(diagnostics$vpc_categorical) || !"vpc_categorical" %in% payload) NULL else .liber_gui_result(diagnostics$vpc_categorical),
    vpc_count = if (is.null(diagnostics$vpc_count) || !"vpc_count" %in% payload) NULL else .liber_gui_result(diagnostics$vpc_count),
    vpc_tte = if (is.null(diagnostics$vpc_tte) || !"vpc_tte" %in% payload) NULL else .liber_gui_result(diagnostics$vpc_tte),
    vpc_competing = if (is.null(diagnostics$vpc_competing) || !"vpc_competing" %in% payload) NULL else .liber_gui_result(diagnostics$vpc_competing),
    vpc_recurrent = if (is.null(diagnostics$vpc_recurrent) || !"vpc_recurrent" %in% payload) NULL else .liber_gui_result(diagnostics$vpc_recurrent),
    bootstrap = if (is.null(diagnostics$bootstrap) || !"bootstrap" %in% payload) NULL else .liber_gui_result(diagnostics$bootstrap),
    profile = if (is.null(diagnostics$profile) || !"profile" %in% payload) NULL else .liber_gui_result(diagnostics$profile),
    sir = if (is.null(diagnostics$sir) || !"sir" %in% payload) NULL else .liber_gui_result(diagnostics$sir),
    ppc = if (is.null(diagnostics$ppc) || !"ppc" %in% payload) NULL else .liber_gui_result(diagnostics$ppc),
    waic = if (is.null(diagnostics$waic) || !"waic" %in% payload) NULL else .liber_gui_result(diagnostics$waic),
    psis_loo = if (is.null(diagnostics$psis_loo) || !"psis_loo" %in% payload) NULL else .liber_gui_result(diagnostics$psis_loo),
    scm = if (is.null(diagnostics$scm) || !"scm" %in% payload) NULL else .liber_gui_result(diagnostics$scm)
  )
}

.liber_gui_hmm <- function(decoded = NULL, available = FALSE, limit = 50000L) {
  unloaded <- function() list(
    available = isTRUE(available), loaded = FALSE, states = list(), rows = list(),
    sequence_summary = list(), observations = 0L, sequences = 0L,
    truncated = FALSE, log_likelihood = NULL, eta_type = ""
  )
  if (is.null(decoded)) return(unloaded())
  if (!inherits(decoded, "nm_hmm_decode")) {
    .nm_stop("`decoded` must be returned by `nm_hmm_decode()`.")
  }
  method <- as.character(attr(decoded, "method", exact = TRUE) %||% "")
  if (!identical(method, "all")) {
    .nm_stop("The GUI HMM payload requires `nm_hmm_decode(..., method = \"all\")`.")
  }
  state_names <- as.character(attr(decoded, "states", exact = TRUE) %||% character())
  state_keys <- make.names(state_names, unique = TRUE)
  frame <- as.data.frame(decoded, stringsAsFactors = FALSE)
  observed <- if ("HMM_ROW_NLL" %in% names(frame)) {
    is.finite(suppressWarnings(as.numeric(frame$HMM_ROW_NLL)))
  } else rep(TRUE, nrow(frame))
  frame <- frame[observed, , drop = FALSE]
  frame$SUBJECT <- if ("ID" %in% names(frame)) frame$ID else frame$.ID_INDEX
  frame$SEQUENCE <- if ("DVID" %in% names(frame)) frame$DVID else 1L
  keep <- unique(c(
    "SUBJECT", "SEQUENCE", "TIME", "DVID", "HMM_ROW_NLL",
    grep("^HMM_(FILTER|SMOOTH|VITERBI)_", names(frame), value = TRUE)
  ))
  keep <- intersect(keep, names(frame))
  total_observations <- nrow(frame)
  summary <- as.data.frame(
    attr(decoded, "sequence_summary", exact = TRUE) %||% data.frame(),
    stringsAsFactors = FALSE
  )
  if (nrow(summary)) {
    summary$SUBJECT <- if ("ID" %in% names(summary)) {
      summary$ID
    } else summary$.ID_INDEX
    summary$SEQUENCE <- if ("DVID" %in% names(summary)) {
      summary$DVID
    } else if ("HMM_SEQUENCE" %in% names(summary)) {
      summary$HMM_SEQUENCE
    } else 1L
    summary_keep <- intersect(unique(c(
      "SUBJECT", "SEQUENCE", "LOG_LIKELIHOOD", "VITERBI_LOG_JOINT",
      "VITERBI_LOG_POSTERIOR"
    )), names(summary))
    summary <- summary[, summary_keep, drop = FALSE]
  }
  list(
    available = TRUE, loaded = TRUE,
    states = unname(lapply(seq_along(state_names), function(index) list(
      label = state_names[[index]], key = state_keys[[index]], index = index
    ))),
    rows = .liber_gui_rows(frame[, keep, drop = FALSE], limit),
    sequence_summary = .liber_gui_rows(summary),
    observations = total_observations,
    sequences = nrow(summary),
    truncated = total_observations > as.integer(limit),
    log_likelihood = as.numeric(attr(decoded, "log_likelihood", exact = TRUE)),
    eta_type = as.character(attr(decoded, "eta_type", exact = TRUE) %||% "")
  )
}

.liber_gui_kalman <- function(decoded = NULL, available = FALSE, limit = 50000L) {
  unloaded <- function() list(
    available = isTRUE(available), loaded = FALSE, states = list(), rows = list(),
    observations = 0L, sequences = 0L, truncated = FALSE,
    log_likelihood = NULL, eta_type = "", filter = "", smoother = ""
  )
  if (is.null(decoded)) return(unloaded())
  if (!inherits(decoded, "nm_kalman_decode")) {
    .nm_stop("`decoded` must be returned by `nm_kalman_decode()`.")
  }
  state_names <- as.character(attr(decoded, "states", exact = TRUE) %||% character())
  state_keys <- make.names(state_names, unique = TRUE)
  frame <- as.data.frame(decoded, stringsAsFactors = FALSE)
  observed <- if ("KF_ROW_NLL" %in% names(frame)) {
    is.finite(suppressWarnings(as.numeric(frame$KF_ROW_NLL)))
  } else rep(TRUE, nrow(frame))
  frame <- frame[observed, , drop = FALSE]
  frame$SUBJECT <- if ("ID" %in% names(frame)) frame$ID else frame$.ID_INDEX
  frame$SEQUENCE <- if ("DVID" %in% names(frame)) frame$DVID else 1L
  if ("KF_INNOVATION_VARIANCE" %in% names(frame)) {
    denominator <- sqrt(suppressWarnings(as.numeric(frame$KF_INNOVATION_VARIANCE)))
    frame$KF_STANDARDIZED_INNOVATION <- suppressWarnings(
      as.numeric(frame$KF_INNOVATION) / denominator
    )
    frame$KF_STANDARDIZED_INNOVATION[!is.finite(frame$KF_STANDARDIZED_INNOVATION)] <- NA_real_
  }
  keep <- unique(c(
    "SUBJECT", "SEQUENCE", "TIME", "DVID", "DV", "KF_INNOVATION",
    "KF_INNOVATION_VARIANCE", "KF_STANDARDIZED_INNOVATION", "KF_ROW_NLL",
    grep("^KF_(PRED|FILTER|SMOOTH|FILTER_SD|SMOOTH_SD)_", names(frame), value = TRUE)
  ))
  keep <- intersect(keep, names(frame))
  total_observations <- nrow(frame)
  sequence_keys <- if (nrow(frame)) {
    unique(paste(frame$SUBJECT, frame$SEQUENCE, sep = "\r"))
  } else character()
  list(
    available = TRUE, loaded = TRUE,
    states = unname(lapply(seq_along(state_names), function(index) list(
      label = state_names[[index]], key = state_keys[[index]], index = index
    ))),
    rows = .liber_gui_rows(frame[, keep, drop = FALSE], limit),
    observations = total_observations,
    sequences = length(sequence_keys),
    truncated = total_observations > as.integer(limit),
    log_likelihood = as.numeric(attr(decoded, "log_likelihood", exact = TRUE)),
    eta_type = as.character(attr(decoded, "eta_type", exact = TRUE) %||% ""),
    filter = as.character(attr(decoded, "filter", exact = TRUE) %||% "linear"),
    smoother = as.character(attr(decoded, "smoother", exact = TRUE) %||% "RTS")
  )
}

.liber_gui_report_design <- function(design = NULL) {
  if (!inherits(design, "nm_report_design")) return(NULL)
  list(
    id = design$id,
    title = design$title,
    name = design$style$filename %||% "liberation-report",
    directory = design$style$output_directory %||% "",
    formats = unname(as.character(design$formats)),
    updated = design$updated,
    blocks = unname(lapply(design$blocks, function(block) list(
      id = block$id, type = block$type, title = block$title,
      source = block$source, text = block$text,
      run_ids = unname(as.character(block$run_ids)),
      elements = unname(as.character(block$elements)),
      options = block$options %||% list()
    )))
  )
}

#' React workbench for LibeRation
#'
#' @param model Optional [nm_model()] or [NMEngine].
#' @param data Optional NONMEM-style dataset.
#' @param jobs Optional job table, such as `LibeRQueue$list()`.
#' @param result Optional latest simulation/result summary.
#' @param fit Optional fitted model used for parameter and diagnostic panels.
#' @param report Optional generated [nm_report()].
#' @param report_design Optional saved [nm_report_design()] restored by the
#'   visual report designer.
#' @param diagnostics Optional saved VPC, NPC, and NPDE results for the selected
#'   estimation run.
#' @param hmm Optional decoded HMM GUI payload. When omitted, availability is
#'   inferred from the selected model and fit and rows remain lazy.
#' @param kalman Optional decoded linear state-space GUI payload. When omitted,
#'   availability is inferred from the selected model and fit and rows remain
#'   lazy.
#' @param log Optional application-log payload.
#' @param job_log Optional stdout/stderr lines for the selected queued job.
#' @param server Optional runtime/server status passed to the workbench.
#' @param workspace Optional [nm_workspace()] and current project metadata.
#' @param library Optional LibeRary catalogue payload.
#' @param ai Optional local AI settings for browser WebLLM and loopback-only
#'   Ollama/ellmer backends, independent Help and Report context-window
#'   choices, and model catalogues.
#' @param ai_context Optional compact, on-demand summaries of saved project
#'   runs supplied to the selected local Help model. Full result datasets are
#'   never included in this payload.
#' @param report_ai_context Optional detailed, on-demand summaries of the runs
#'   selected in the visual report workflow.
#' @param report_directory Default report output directory displayed by the
#'   visual report builder.
#' @param output_catalog Optional draft output catalogue used by the GUI after
#'   validation but before editor changes are applied.
#' @param run_output Optional selected model-run output columns, aligned by a
#'   `.ROW` column or by row position. These are loaded into Data explorer only
#'   when its row payload is requested.
#' @param data_payload Whether dataset rows are included in the browser payload.
#'   When false, only dataset metadata and column names are included.
#' @param gof_payload Whether GOF rows are generated when `fit` is an [nm_fit].
#' @param diagnostic_payload Names of saved diagnostics whose plot data should
#'   be included. Availability metadata is always included.
#' @param task Current non-blocking GUI task state.
#' @param input_id Shiny event input prefix.
#' @param width,height Widget dimensions.
#' @param elementId Optional HTML widget element id.
#' @export
liber_workbench <- function(model = NULL, data = NULL, jobs = NULL, result = NULL,
                             fit = NULL, report = NULL, report_design = NULL,
                             diagnostics = NULL, hmm = NULL, kalman = NULL,
                             log = NULL, job_log = NULL,
                             server = NULL,
                             workspace = NULL,
                             library = NULL, ai = NULL, ai_context = NULL,
                             report_ai_context = NULL, report_directory = "",
                             output_catalog = NULL,
                             run_output = if (inherits(fit, "nm_fit")) fit$output else NULL,
                             data_payload = TRUE, gof_payload = TRUE,
                             diagnostic_payload = names(diagnostics),
                             task = list(
                               running = FALSE, id = "", label = "",
                               cancellable = FALSE
                             ),
                             input_id = "liber_workbench", width = NULL,
                            height = "780px", elementId = NULL) {
  jobs <- as.data.frame(jobs %||% data.frame(), stringsAsFactors = FALSE)
  model_payload <- .liber_gui_model(model, output_catalog = output_catalog)
  fit_payload <- if (is.list(fit) && !inherits(fit, "nm_fit") &&
                     !is.null(fit$available)) {
    fit
  } else {
    .liber_gui_fit(fit, include_gof = gof_payload)
  }
  hmm_payload <- if (is.list(hmm) && !inherits(hmm, "nm_hmm_decode") &&
                     !is.null(hmm$available)) {
    hmm
  } else {
    .liber_gui_hmm(
      hmm,
      available = !is.null(model_payload$hmm) && isTRUE(fit_payload$available)
    )
  }
  kalman_payload <- if (is.list(kalman) && !inherits(kalman, "nm_kalman_decode") &&
                        !is.null(kalman$available)) {
    kalman
  } else {
    .liber_gui_kalman(
      kalman,
      available = !is.null(model_payload$kalman) && isTRUE(fit_payload$available)
    )
  }
  content <- reactR::component("LibeRWorkbench", list(
    model = model_payload,
    dataset = .liber_gui_data(
      data, include_rows = data_payload,
      run_output = if (isTRUE(data_payload)) run_output else NULL
    ),
    jobs = unname(lapply(seq_len(nrow(jobs)), function(i) as.list(jobs[i, , drop = FALSE]))),
    result = .liber_gui_result(result),
    diagnostics = .liber_gui_diagnostics(diagnostics, diagnostic_payload),
    fit = fit_payload,
    hmm = hmm_payload,
    kalman = kalman_payload,
    report = .liber_gui_report(report),
    report_design = .liber_gui_report_design(report_design),
    log = log %||% list(level = "info", current = "Workbench ready",
                       history = "Workbench ready"),
    job_log = as.character(job_log %||% character()),
    workspace = workspace %||% .liber_gui_workspace(),
    library = library %||% .liber_gui_library(),
    ai_context = ai_context %||% list(
      available = FALSE, project = "", project_name = "", request_id = "",
      scope = "index", message = "Project result summaries have not been requested.",
      runs = list()
    ),
    report_ai_context = report_ai_context %||% list(
      available = FALSE, project = "", project_name = "", request_id = "",
      run_ids = character(), message = "Report evidence has not been requested.",
      runs = list()
    ),
    report_directory = as.character(report_directory %||% "")[[1L]],
    ai = ai %||% list(
      activated = FALSE, consented = FALSE,
      backend = "webllm", ollama_allowed = FALSE,
      help_model = .liber_ai_default_help_model(),
      report_model = .liber_ai_default_report_model(),
      help_context = "auto", report_context = "auto",
      ollama_url = .liber_ollama_default_url(),
      ollama_help_model = "", ollama_report_model = "same_as_help",
      ollama_models = list(),
      model = .liber_ai_default_help_model(),
      worker_url = "", models = list(), secure_context = TRUE
    ),
    server = server %||% list(
      mode = "local", connected = TRUE, platform = R.version$platform,
      worker = "in-process", isolation = "current R session"
    ),
    support = unname(lapply(seq_len(nrow(nm_support_matrix())), function(i) {
      as.list(nm_support_matrix()[i, , drop = FALSE])
    })),
    task = task,
    inputId = input_id
  ))
  htmlwidgets::createWidget(
    name = "liberWorkbench", reactR::reactMarkup(content),
    width = width, height = height, package = "LibeRation", elementId = elementId
  )
}

#' @noRd
widget_html.liberWorkbench <- function(id, style, class, ...) {
  htmltools::attachDependencies(
    htmltools::tags$div(id = id, class = class, style = style),
    list(
      reactR::html_dependency_corejs(),
      reactR::html_dependency_react(),
      reactR::html_dependency_reacttools()
    )
  )
}

#' Shiny output for the LibeR workbench
#' @param outputId Shiny output id.
#' @param width,height CSS dimensions.
#' @export
liberWorkbenchOutput <- function(outputId, width = "100%", height = "100vh") {
  htmlwidgets::shinyWidgetOutput(
    outputId, "liberWorkbench", width, height, package = "LibeRation"
  )
}

.liber_full_page_ui <- function(head, output) {
  head <- htmltools::tagAppendChild(
    head,
    htmltools::tags$style(htmltools::HTML(paste(
      "html, body { width: 100%; height: 100%; margin: 0; overflow: hidden; }",
      "body > .container-fluid { width: 100%; height: 100vh;",
      "min-width: 0; margin: 0; padding: 0; overflow: hidden; }"
    )))
  )
  shiny::fluidPage(
    head,
    htmltools::tags$div(
      class = "liberation-app-root",
      style = paste(
        "width: 100%; height: 100vh; min-width: 0;",
        "margin: 0; padding: 0; overflow: hidden;"
      ),
      output
    )
  )
}

#' Render a LibeR workbench in Shiny
#' @param expr Expression returning [liber_workbench()].
#' @param env Evaluation environment.
#' @param quoted Whether `expr` is quoted.
#' @export
renderLiberWorkbench <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  htmlwidgets::shinyRenderWidget(expr, liberWorkbenchOutput, env, quoted = TRUE)
}

.liber_estimation_arguments <- function(event) {
  method <- toupper(as.character(event$method %||% "FOCEI"))
  arguments <- list(
    method = method,
    maxit = as.integer(event$maxit %||% 200L),
    eta_maxit = as.integer(event$etaMaxit %||% 100L),
    tolerance = as.numeric(event$tolerance %||% 1e-6),
    n_cores = max(1L, as.integer(event$nCores %||% 1L)),
    print_every = max(0L, as.integer(event$printEvery %||% 0L)),
    covariance = isTRUE(event$covariance),
    covariance_type = as.character(event$covarianceType %||% "sandwich"),
    covariance_tolerance = as.numeric(event$covarianceTolerance %||% 1e-8),
    covariance_samples = as.integer(event$covarianceSamples %||% 200L),
    covariance_seed = as.integer(event$covarianceSeed %||%
      event$methodSeed %||% 20260713L)
  )
  if (!is.null(event$numericalMode)) {
    arguments$numerical_mode <- .nm_numerical_mode(event$numericalMode)
  }
  if (identical(method, "IMP")) {
    arguments$n_imp <- as.integer(event$nImp %||% 200L)
    arguments$seed <- as.integer(event$methodSeed %||% 20260713L)
  } else if (identical(method, "GQ")) {
    arguments$gq_order <- as.integer(event$gqOrder %||% 5L)
    arguments$gq_grid <- as.character(event$gqGrid %||% "auto")
    arguments$gq_level <- as.integer(event$gqLevel %||% 3L)
    arguments$gq_adaptive <- isTRUE(event$gqAdaptive %||% TRUE)
    arguments$gq_max_points <- as.integer(event$gqMaxPoints %||% 100000L)
  } else if (identical(method, "SAEM")) {
    arguments$n_iter <- as.integer(event$nIter %||% event$maxit %||% 200L)
    arguments$burn <- as.integer(event$burn %||% floor(arguments$n_iter / 3))
    arguments$mcmc_steps <- as.integer(event$mcmcSteps %||% 2L)
    arguments$seed <- as.integer(event$methodSeed %||% 20260713L)
  } else if (identical(method, "BAYES")) {
    arguments$n_burn <- as.integer(event$nBurn %||% 500L)
    arguments$n_sample <- as.integer(event$nSample %||% 1000L)
    arguments$n_thin <- as.integer(event$nThin %||% 1L)
    arguments$seed <- as.integer(event$methodSeed %||% 20260713L)
  } else if (method %in% c("HMC", "NUTS")) {
    arguments$n_warmup <- as.integer(event$nBurn %||% 500L)
    arguments$n_sample <- as.integer(event$nSample %||% 1000L)
    arguments$n_thin <- as.integer(event$nThin %||% 1L)
    arguments$n_chains <- as.integer(event$nChains %||% 4L)
    arguments$target_acceptance <- as.numeric(event$targetAcceptance %||% 0.8)
    arguments$max_depth <- as.integer(event$maxTreeDepth %||% 10L)
    arguments$n_leapfrog <- as.integer(event$nLeapfrog %||% 10L)
    arguments$hmc_metric <- as.character(event$hmcMetric %||% "auto")
    arguments$seed <- as.integer(event$methodSeed %||% 20260719L)
  } else if (method %in% c("NPML", "NPAG")) {
    arguments$np_points <- as.integer(event$npPoints %||% 25L)
    arguments$np_cycles <- as.integer(event$npCycles %||% 3L)
    arguments$np_max_support <- as.integer(event$npMaxSupport %||% 100L)
    arguments$np_grid_step <- as.numeric(event$npGridStep %||% 1)
    arguments$seed <- as.integer(event$methodSeed %||% 20260719L)
  }
  arguments
}

.liber_estimation_stages <- function(event) {
  raw <- event$stages %||% list(event)
  if (is.data.frame(raw)) raw <- lapply(seq_len(nrow(raw)), function(i) as.list(raw[i, , drop = FALSE]))
  if (!is.list(raw) || !length(raw)) raw <- list(event)
  lapply(raw, function(stage) {
    controls <- .liber_estimation_arguments(stage)
    method <- controls$method
    controls$method <- NULL
    do.call(nm_est_stage, c(list(method = method), controls))
  })
}
