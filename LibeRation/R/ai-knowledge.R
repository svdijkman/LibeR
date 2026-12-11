# Installed documentation retrieval and fit-quality guidance for local AI.
.liber_ai_documentation_cache <- new.env(parent = emptyenv())

.liber_ai_fit_quality_guide <- function() {
  paste(
    "Judge model fitness as a weight of evidence, never from one plot or number.",
    "First require successful minimization, stable gradients/conditional modes,",
    "plausible non-boundary parameters, and an estimable covariance matrix.",
    "Compare OFV only for fits using the same observations and likelihood;",
    "use likelihood-ratio reasoning for nested models and AIC/BIC plus predictive",
    "performance for non-nested models. Inspect DV versus PRED/IPRED and expect",
    "CWRES to be approximately centred at zero with SD near one, without trends",
    "against TIME or PRED and with relatively few values outside +/-2.",
    "Review SE/RSE, parameter correlations, covariance conditioning, ETA shrinkage,",
    "VPC/NPDE/NPC, sensitivity analyses, scientific plausibility, and intended use.",
    "A converged run is not automatically a good model, and a lower OFV does not",
    "justify added complexity without stable, interpretable improvement."
  )
}

.liber_ai_documentation_index <- function(package) {
  package <- as.character(package)[[1L]]
  version <- tryCatch(
    as.character(utils::packageVersion(package)),
    error = function(error) ""
  )
  key <- paste(package, version, sep = "@")
  if (exists(key, envir = .liber_ai_documentation_cache, inherits = FALSE)) {
    return(get(key, envir = .liber_ai_documentation_cache, inherits = FALSE))
  }
  database <- tryCatch(tools::Rd_db(package), error = function(error) list())
  if (!length(database)) {
    package_path <- tryCatch(
      getNamespaceInfo(asNamespace(package), "path"),
      error = function(error) ""
    )
    manual_path <- file.path(package_path, "man")
    files <- if (dir.exists(manual_path)) {
      list.files(manual_path, pattern = "[.]Rd$", full.names = TRUE)
    } else character()
    database <- stats::setNames(lapply(files, function(path) {
      tryCatch(tools::parse_Rd(path), error = function(error) NULL)
    }), basename(files))
    database <- Filter(Negate(is.null), database)
  }
  index <- unname(lapply(names(database), function(topic) {
    text <- tryCatch(
      paste(
        utils::capture.output(tools::Rd2txt(database[[topic]])),
        collapse = "\n"
      ),
      error = function(error) ""
    )
    text <- gsub(".\b", "", text)
    text <- gsub("[ \t]+", " ", text)
    text <- gsub("\n{3,}", "\n\n", text)
    list(
      package = package, topic = sub("[.]Rd$", "", topic),
      text = trimws(text)
    )
  }))
  index <- Filter(function(item) nzchar(item$text), index)
  assign(key, index, envir = .liber_ai_documentation_cache)
  index
}

.liber_ai_documentation_context <- function(question, max_topics = 4L,
                                             max_characters = 2600L) {
  question <- tolower(trimws(as.character(question %||% "")))
  if (!nzchar(question)) return(list())
  words <- unique(regmatches(
    question, gregexpr("[a-z][a-z0-9_]{2,}", question, perl = TRUE)
  )[[1L]])
  words <- setdiff(words, c(
    "the", "and", "for", "with", "how", "can", "does", "what", "from",
    "this", "that", "model", "models", "please", "using", "use",
    "liberation", "libertad", "package"
  ))
  if (!length(words)) words <- question
  index <- unlist(lapply(
    c("LibeRation", "LibeRtAD"), .liber_ai_documentation_index
  ), recursive = FALSE)
  if (!length(index)) return(list())
  score <- vapply(index, function(item) {
    topic <- tolower(item$topic)
    text <- tolower(substr(item$text, 1L, 6000L))
    sum(vapply(words, function(word) {
      as.numeric(grepl(word, topic, fixed = TRUE)) * 4 +
        as.numeric(grepl(word, text, fixed = TRUE))
    }, numeric(1)))
  }, numeric(1))
  keep <- order(score, decreasing = TRUE)
  keep <- keep[score[keep] > 0]
  if (!length(keep)) return(list())
  keep <- utils::head(keep, max(1L, as.integer(max_topics)[[1L]]))
  per_topic <- max(300L, floor(as.integer(max_characters)[[1L]] / length(keep)))
  unname(lapply(keep, function(index_number) {
    item <- index[[index_number]]
    text <- substr(item$text, 1L, per_topic)
    if (nchar(item$text) > per_topic) text <- paste0(text, "\n[excerpt truncated]")
    list(package = item$package, topic = item$topic, excerpt = text)
  }))
}

.liber_ai_fit_quality_summary <- function(fit) {
  if (!inherits(fit, "nm_fit")) return(NULL)
  gof <- tryCatch(nm_gof(fit), error = function(error) NULL)
  if (is.null(gof)) return(list(
    available = FALSE, message = "GOF metrics could not be calculated."
  ))
  observed <- gof$EVID == 0L & gof$MDV == 0L & is.finite(gof$DV)
  gof <- gof[observed, , drop = FALSE]
  finite_mean <- function(value) {
    value <- value[is.finite(value)]
    if (length(value)) mean(value) else NULL
  }
  finite_sd <- function(value) {
    value <- value[is.finite(value)]
    if (length(value) > 1L) stats::sd(value) else NULL
  }
  free_parameters <- sum(!fit$model$THETAS$FIX) +
    sum(!fit$model$OMEGAS$FIX) + sum(!fit$model$SIGMAS$FIX)
  covariance <- fit$covariance %||% NULL
  correlation <- covariance$correlation %||% NULL
  max_correlation <- NULL
  if (is.matrix(correlation) && nrow(correlation) > 1L) {
    values <- abs(correlation[row(correlation) != col(correlation)])
    values <- values[is.finite(values)]
    if (length(values)) max_correlation <- max(values)
  }
  etab <- tryCatch(nm_etab(fit), error = function(error) NULL)
  cwres <- gof$CWRES %||% numeric()
  list(
    available = TRUE, observations = nrow(gof),
    free_parameters = free_parameters,
    aic = fit$objective + 2 * free_parameters,
    bic = fit$objective + log(max(1L, nrow(gof))) * free_parameters,
    population_rmse = sqrt(finite_mean((gof$DV - gof$PRED)^2)),
    individual_rmse = sqrt(finite_mean((gof$DV - gof$IPRED)^2)),
    cwres_mean = finite_mean(cwres), cwres_sd = finite_sd(cwres),
    cwres_outside_2_fraction = finite_mean(abs(cwres) > 2),
    covariance_status = if (is.null(covariance)) "not requested" else
      as.character(covariance$status %||% "completed"),
    covariance_condition = covariance$condition %||% NULL,
    maximum_absolute_parameter_correlation = max_correlation,
    eta_shrinkage = etab$shrinkage %||% NULL
  )
}
