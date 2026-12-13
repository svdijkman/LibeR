# Subject-data views, tape pools, and estimation-context construction.
# Split from estimation.R as a behaviour-preserving source move.

.nm_estimation_context_build <- function(model, data, n_cores = 1L, method = NULL) {
  engine <- if (inherits(model, "NMEngine")) model else nm_compile(model)
  model <- engine$model
  data <- .nm_engine_data(model, data)
  if (!is.null(model$MU) && nrow(model$MU)) {
    declared <- unique(unlist(strsplit(
      paste(model$MU$COVARIATES, collapse = ";"), "\\s*[;,]\\s*", perl = TRUE
    )))
    declared <- declared[nzchar(declared)]
    for (covariate in declared) {
      if (!covariate %in% names(data)) {
        .nm_stop("MU covariate `", covariate, "` is absent from the dataset.")
      }
      varying <- vapply(split(data[[covariate]], data$.ID_INDEX), function(value) {
        length(unique(value[!is.na(value)])) > 1L
      }, logical(1))
      if (any(varying)) {
        .nm_stop(
          "MU covariate `", covariate,
          "` varies within subject; MU references require subject-level covariates."
        )
      }
    }
  }
  user_likelihood <- identical(model$LIK_CONFIG$error, "likelihood")
  if (model$LIK_CONFIG$error == "none" || (!user_likelihood && !nrow(model$SIGMAS))) {
    .nm_stop("Estimation requires a residual error model or a compiled user likelihood.")
  }
  omega_diagonal <- model$OMEGAS$ROW == model$OMEGAS$COL
  if ((!user_likelihood && any(model$SIGMAS$Value <= 0)) ||
      any(model$OMEGAS$Value[omega_diagonal] <= 0)) {
    .nm_stop("Initial SIGMA and diagonal OMEGA values must be positive.")
  }
  n_subjects <- length(unique(data$.ID_INDEX))
  n_cores <- as.integer(n_cores)
  if (length(n_cores) != 1L || is.na(n_cores) || n_cores < 1L) {
    .nm_stop("`n_cores` must be a positive integer.")
  }
  n_cores <- min(n_cores, max(n_subjects, 1L))
  expanded_n_eta <- .nm_eta_columns(model, data)
  tape_profile <- if (!is.null(method) && identical(toupper(method), "FO")) "fo" else "full"
  use_subject_views <- isTRUE(getOption("LibeRation.subject_data_views", TRUE))
  subject_store <- if (use_subject_views) .nm_subject_store(data) else NULL
  subject_data <- if (use_subject_views) NULL else
    lapply(seq_len(n_subjects), function(index) .nm_subject_data(data, index))
  subject_input <- function(index) {
    if (use_subject_views) .nm_subject_store_view(subject_store, index) else
      subject_data[[index]]
  }
  prediction_pool <- new.env(parent = emptyenv())
  objective_pool <- new.env(parent = emptyenv())
  shared_fo_objective <- identical(tape_profile, "fo") &&
    isTRUE(getOption("LibeRation.fo_objective_tape_sharing", TRUE)) &&
    .nm_shared_fo_objective_eligible(model)
  subjects <- lapply(seq_len(n_subjects), function(index) {
    current_data <- subject_input(index)
    prediction_tape <- .nm_prediction_pool_tape(
      prediction_pool, engine, current_data, model$THETAS$Value,
      model$SIGMAS$Value, expanded_n_eta
    )
    objective <- if (shared_fo_objective) {
      .nm_objective_pool_tape(
        objective_pool, engine, current_data, model$THETAS$Value,
        model$SIGMAS$Value, model$OMEGAS$Value, expanded_n_eta,
        prediction_tape
      )
    } else list(tape = NULL, recorded = TRUE)
    .NMSubjectEvaluator$new(
      engine, current_data, model$THETAS$Value,
      model$SIGMAS$Value, model$OMEGAS$Value, n_eta = expanded_n_eta,
      prediction_tape = prediction_tape, objective_tape = objective$tape,
      objective_tape_recorded = objective$recorded,
      data_store = subject_store,
      data_subject = if (use_subject_views) index else NA_integer_,
      tape_profile = tape_profile
    )
  })
  native_subject_threads <- 1L
  stochastic_method <- toupper(method %||% "")
  fused_native_thread_eligible <- n_cores > 1L &&
    isTRUE(getOption("LibeRation.native_subject_threads", TRUE)) &&
    identical(model$NUMERICAL_MODE %||% "nonmem_compatibility", "liber_optimized") &&
    stochastic_method %in% c("SAEM", "BAYES") &&
    all(vapply(subjects, function(evaluator) {
      startsWith(
        evaluator$prediction_tape$propagation_kernel %||% "",
        "specialized-advan"
      )
    }, logical(1)))
  cppad_native_thread_eligible <- n_cores > 1L &&
    isTRUE(getOption("LibeRation.cppad_subject_threads", TRUE)) &&
    identical(model$NUMERICAL_MODE %||% "nonmem_compatibility", "liber_optimized") &&
    stochastic_method %in% c("ITS", "IMP")
  native_thread_eligible <- fused_native_thread_eligible ||
    cppad_native_thread_eligible
  if (native_thread_eligible) native_subject_threads <- n_cores
  parallel_state <- NULL
  if (n_cores > 1L && native_subject_threads == 1L) {
    starts <- floor((seq_len(n_cores) - 1L) * n_subjects / n_cores) + 1L
    ends <- floor(seq_len(n_cores) * n_subjects / n_cores)
    chunks <- Map(seq.int, starts, ends)
    cluster <- parallel::makePSOCKcluster(n_cores, outfile = "")
    # Configure the worker library search path before a closure from this
    # namespace is unserialized. Otherwise an older installed LibeRation can be
    # loaded from the default user library before the initialization body gets
    # a chance to update .libPaths().
    configure_library_paths <- function(library_paths) {
      .libPaths(unique(c(library_paths, .libPaths())))
      invisible(.libPaths())
    }
    environment(configure_library_paths) <- baseenv()
    parallel::clusterCall(cluster, configure_library_paths, .libPaths())
    initialized <- tryCatch({
      parallel::clusterApply(
        cluster, seq_along(chunks),
        function(index, data_chunks, specification, theta, sigma, omega,
                 n_eta, tape_profile, library_paths, use_subject_views) {
          .libPaths(unique(c(library_paths, .libPaths())))
          namespace <- asNamespace("LibeRation")
          compiler <- get("nm_compile", envir = namespace)
          evaluator_class <- get(".NMSubjectEvaluator", envir = namespace)
          prediction_pool_tape <- get(".nm_prediction_pool_tape", envir = namespace)
          objective_pool_tape <- get(".nm_objective_pool_tape", envir = namespace)
          subject_store_create <- get(".nm_subject_store", envir = namespace)
          subject_store_view <- get(".nm_subject_store_view", envir = namespace)
          shared_fo_eligible <- get(
            ".nm_shared_fo_objective_eligible", envir = namespace
          )
          compiled <- compiler(specification)
          prediction_pool <- new.env(parent = emptyenv())
          objective_pool <- new.env(parent = emptyenv())
          share_objective <- identical(tape_profile, "fo") &&
            shared_fo_eligible(specification)
          worker_store <- if (use_subject_views) {
            subject_store_create(data_chunks[[index]])
          } else NULL
          subject_count <- if (use_subject_views) {
            length(worker_store$subject_ids)
          } else length(data_chunks[[index]])
          evaluators <- lapply(seq_len(subject_count), function(subject) {
            subject_data <- if (use_subject_views) {
              subject_store_view(worker_store, subject)
            } else data_chunks[[index]][[subject]]
            prediction_tape <- prediction_pool_tape(
              prediction_pool, compiled, subject_data, theta, sigma, n_eta
            )
            objective <- if (share_objective) {
              objective_pool_tape(
                objective_pool, compiled, subject_data, theta, sigma, omega,
                n_eta, prediction_tape
              )
            } else list(tape = NULL, recorded = TRUE)
            evaluator_class$new(
              compiled, subject_data, theta, sigma, omega, n_eta = n_eta,
              prediction_tape = prediction_tape,
              objective_tape = objective$tape,
              objective_tape_recorded = objective$recorded,
              data_store = worker_store,
              data_subject = if (use_subject_views) subject else NA_integer_,
              tape_profile = tape_profile
            )
          })
          state <- new.env(parent = emptyenv())
          state$subjects <- evaluators
          state$model <- specification
          state$subject_store <- worker_store
          registry <- get(".nm_parallel_registry", envir = namespace)
          registry$state <- state
          TRUE
        },
        data_chunks = if (use_subject_views) {
          lapply(chunks, function(rows) .nm_subject_store_chunk(subject_store, rows))
        } else {
          lapply(chunks, function(rows) subject_data[rows])
        },
        specification = model, theta = model$THETAS$Value,
        sigma = model$SIGMAS$Value, omega = model$OMEGAS$Value,
        n_eta = expanded_n_eta, tape_profile = tape_profile,
        use_subject_views = use_subject_views,
        library_paths = .libPaths()
      )
      TRUE
    }, error = identity)
    if (inherits(initialized, "error")) {
      try(parallel::stopCluster(cluster), silent = TRUE)
      .nm_stop("Unable to initialize parallel estimation workers: ",
               conditionMessage(initialized))
    }
    parallel_state <- list(cluster = cluster, chunks = chunks, n_cores = n_cores)
  }
  list(engine = engine, model = model, data = data, subjects = subjects,
       subject_store = subject_store,
       subject_data_layout = if (use_subject_views) "native-row-view" else "copied",
       n_subjects = n_subjects, n_eta = expanded_n_eta,
       parallel = parallel_state,
       native_subject_threads = native_subject_threads,
       shared_fo_objective = shared_fo_objective)
}

.nm_estimation_context_cache <- new.env(parent = emptyenv())
.nm_estimation_context_cache$.order <- character()

.nm_estimation_context_cache_clear <- function() {
  keys <- setdiff(ls(.nm_estimation_context_cache, all.names = TRUE), ".order")
  if (length(keys)) rm(list = keys, envir = .nm_estimation_context_cache)
  .nm_estimation_context_cache$.order <- character()
  invisible(NULL)
}

.nm_estimation_context <- function(model, data, n_cores = 1L, method = NULL) {
  definition <- if (inherits(model, "NMEngine")) model$model else model
  cacheable <- identical(toupper(method %||% ""), "FO") &&
    identical(as.integer(n_cores), 1L) &&
    isTRUE(getOption("LibeRation.fo_context_cache", TRUE)) &&
    .nm_shared_fo_objective_eligible(definition)
  if (!cacheable) {
    context <- .nm_estimation_context_build(model, data, n_cores, method)
    context$cache_hit <- FALSE
    return(context)
  }
  signature <- list(
    version = 2L, method = "FO", model = definition,
    data = as.data.frame(data, stringsAsFactors = FALSE),
    tape_options = list(
      sharing = getOption("LibeRation.fo_objective_tape_sharing", TRUE),
      low_rank = getOption("LibeRation.fo_low_rank", TRUE),
      low_rank_tolerance = getOption(
        "LibeRation.fo_low_rank_tolerance", 1e-9
      ),
      low_rank_condition_tolerance = getOption(
        "LibeRation.fo_low_rank_condition_tolerance", 1e-12
      ),
      tape_guard_radius = getOption("LibeRation.tape_guard_radius", 0.5),
      subject_data_views = getOption("LibeRation.subject_data_views", TRUE)
    )
  )
  key <- .nm_structure_key(signature)
  if (exists(key, envir = .nm_estimation_context_cache, inherits = FALSE)) {
    entry <- get(key, envir = .nm_estimation_context_cache, inherits = FALSE)
    if (identical(entry$signature, signature)) {
      context <- entry$context
      .nm_estimation_context_cache$.order <- c(
        setdiff(.nm_estimation_context_cache$.order, key), key
      )
      context$cache_hit <- TRUE
      return(context)
    }
  }
  context <- .nm_estimation_context_build(model, data, n_cores, method)
  context$cache_hit <- FALSE
  assign(key, list(signature = signature, context = context),
         envir = .nm_estimation_context_cache)
  .nm_estimation_context_cache$.order <- c(
    .nm_estimation_context_cache$.order, key
  )
  limit <- max(1L, as.integer(getOption("LibeRation.fo_context_cache_size", 4L)))
  while (length(.nm_estimation_context_cache$.order) > limit) {
    drop <- .nm_estimation_context_cache$.order[[1L]]
    rm(list = drop, envir = .nm_estimation_context_cache)
    .nm_estimation_context_cache$.order <-
      .nm_estimation_context_cache$.order[-1L]
  }
  context
}

