# Diagnostic/uncertainty/SCM execution over existing public algorithms.
.liber_execute_diagnostics <- function(fit, options) {
  selected <- unique(tolower(as.character(unlist(
    options$types %||% character()
  ))))
  selected <- intersect(selected, c(
    "vpc", "npc", "npde", "vpc_categorical", "vpc_count",
    "vpc_tte", "vpc_competing", "vpc_recurrent"
  ))
  if (!length(selected)) .nm_stop("Select at least one diagnostic.")
  nsim <- max(20L, as.integer(options$nsim %||% 200L))
  seed <- as.integer(options$seed %||% 20260713L)
  created <- list()
  if ("vpc" %in% selected) {
    created$vpc <- nm_vpc(
      fit, nsim = nsim, seed = seed,
      pc_correct = isTRUE(options$pcCorrect),
      stratify = options$stratify %||% NULL
    )
  }
  if ("npc" %in% selected) {
    created$npc <- nm_npc(fit, nsim = nsim, seed = seed)
  }
  if ("npde" %in% selected) {
    created$npde <- nm_npde(fit, nsim = nsim, seed = seed)
  }
  if ("vpc_categorical" %in% selected) {
    created$vpc_categorical <- nm_vpc_categorical(
      fit, outcome = as.character(options$categoricalOutcome %||% "DV"),
      nsim = nsim, seed = seed
    )
  }
  if ("vpc_count" %in% selected) {
    created$vpc_count <- nm_vpc_count(
      fit, outcome = as.character(options$countOutcome %||% "DV"),
      dvid = suppressWarnings(as.numeric(options$countDvid %||% NA_real_)),
      nsim = nsim, seed = seed
    )
  }
  if ("vpc_tte" %in% selected) {
    created$vpc_tte <- nm_vpc_tte(
      fit, event = as.character(options$tteEvent %||% "DV"),
      nsim = nsim, seed = seed
    )
  }
  if ("vpc_competing" %in% selected) {
    created$vpc_competing <- nm_vpc_competing(
      fit, event = as.character(options$tteEvent %||% "DV"),
      dvid = suppressWarnings(as.numeric(
        options$competingDvid %||% NA_real_
      )),
      nsim = nsim, seed = seed
    )
  }
  if ("vpc_recurrent" %in% selected) {
    created$vpc_recurrent <- nm_vpc_recurrent(
      fit, event = as.character(options$tteEvent %||% "DV"),
      dvid = suppressWarnings(as.numeric(
        options$recurrentDvid %||% NA_real_
      )),
      nsim = nsim, seed = seed
    )
  }
  created
}

.liber_execute_uncertainty <- function(fit, options) {
  selected <- unique(tolower(as.character(unlist(
    options$types %||% character()
  ))))
  selected <- intersect(selected, c(
    "bootstrap", "profile", "sir", "ppc", "waic", "psis_loo"
  ))
  if (!length(selected)) {
    .nm_stop("Select bootstrap, profile likelihood, SIR, or a Bayesian diagnostic.")
  }
  created <- list()
  if ("bootstrap" %in% selected) {
    created$bootstrap <- nm_bootstrap(
      fit, n = as.integer(options$replicates %||% 100L),
      seed = as.integer(options$seed %||% 20260713L),
      level = as.numeric(options$level %||% 0.95),
      type = as.character(options$bootstrapType %||% "nonparametric"),
      unit = as.character(options$bootstrapUnit %||% "subject"),
      strata = options$bootstrapStrata %||% NULL,
      cluster = options$bootstrapCluster %||% NULL,
      maxit = as.integer(options$maxit %||% 100L)
    )
  }
  if ("profile" %in% selected) {
    parameters <- trimws(unlist(strsplit(
      as.character(options$parameters %||% ""), "[,;[:space:]]+"
    )))
    parameters <- parameters[nzchar(parameters)]
    created$profile <- nm_profile(
      fit, parameters = if (length(parameters)) parameters else NULL,
      points = as.integer(options$points %||% 9L),
      span = as.numeric(options$span %||% 3),
      level = as.numeric(options$level %||% 0.95),
      maxit = as.integer(options$maxit %||% 100L)
    )
  }
  if ("sir" %in% selected) {
    created$sir <- nm_sir(
      fit,
      n_proposal = as.integer(options$sirProposals %||% 2000L),
      n_resample = as.integer(options$sirResamples %||% 1000L),
      inflation = as.numeric(options$sirInflation %||% 1.5),
      seed = as.integer(options$seed %||% 20260713L)
    )
  }
  bayesian <- intersect(selected, c("ppc", "waic", "psis_loo"))
  if (length(bayesian)) {
    log_lik <- if (any(c("waic", "psis_loo") %in% bayesian)) {
      nm_log_lik(
        fit, draws = as.integer(options$posteriorDraws %||% 200L),
        eta_samples = as.integer(options$etaSamples %||% 64L),
        seed = as.integer(options$seed %||% 20260713L)
      )
    } else NULL
    if ("ppc" %in% bayesian) {
      created$ppc <- nm_ppc(
        fit, draws = as.integer(options$posteriorDraws %||% 200L),
        predictive = as.character(options$predictive %||% "population"),
        stratify = options$posteriorStrata %||% NULL,
        seed = as.integer(options$seed %||% 20260713L)
      )
    }
    if ("waic" %in% bayesian) created$waic <- nm_waic(log_lik)
    if ("psis_loo" %in% bayesian) {
      created$psis_loo <- nm_psis_loo(log_lik)
    }
  }
  created
}

.liber_execute_scm <- function(fit, options) {
  lines <- strsplit(
    as.character(options$candidates %||% ""), "\r?\n", perl = TRUE
  )[[1L]]
  lines <- trimws(lines[nzchar(trimws(lines))])
  if (!length(lines)) {
    .nm_stop("Enter at least one parameter,covariate candidate.")
  }
  fields <- lapply(
    lines, function(line) trimws(strsplit(line, ",", fixed = TRUE)[[1L]])
  )
  item <- function(field, index, default = "") {
    if (length(field) >= index && nzchar(field[[index]])) {
      field[[index]]
    } else default
  }
  candidates <- do.call(rbind, lapply(fields, function(field) data.frame(
    parameter = item(field, 1L),
    covariate = item(field, 2L),
    form = item(field, 3L, "continuous"),
    reference = item(field, 4L, NA_character_),
    category = item(field, 5L, NA_character_),
    stringsAsFactors = FALSE
  )))
  nm_scm(
    fit, candidates,
    direction = as.character(options$direction %||% "both"),
    p_forward = as.numeric(options$pForward %||% 0.05),
    p_backward = as.numeric(options$pBackward %||% 0.01),
    max_steps = as.integer(options$maxSteps %||% 20L),
    maxit = as.integer(options$maxit %||% 100L)
  )
}
