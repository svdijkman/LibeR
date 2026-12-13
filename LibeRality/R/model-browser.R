# Browser read-model projections; catalogue I/O and model adaptation are separate.
.lity_model_route <- function(model) {
  mode <- as.character(model$PRED_MODE %||% "pk")[[1L]]
  advan <- as.integer(model$ADVAN %||% NA_integer_)
  trans <- as.integer(model$TRANS %||% NA_integer_)
  if (identical(mode, "pred") ||
      identical(as.character(model$SOLVER %||% ""), "direct")) {
    return(list(
      mode = "pred",
      label = "Direct $PRED",
      description = "Row-wise direct prediction model; ADVAN/TRANS are not used for propagation."
    ))
  }
  base <- paste0(
    if (is.finite(advan)) paste0("ADVAN", advan) else "ADVAN unspecified",
    if (is.finite(trans)) paste0(" / TRANS", trans) else ""
  )
  if (identical(mode, "pk_pred")) {
    return(list(
      mode = mode,
      label = paste0(base, " + $PRED"),
      description = "ADVAN propagation followed by a post-ADVAN $PRED layer."
    ))
  }
  list(
    mode = "pk", label = base,
    description = "ADVAN/PREDPP-style structural model."
  )
}

.lity_model_name <- function(model, fallback = "Pharmacometric model") {
  value <- attr(model, "name", exact = TRUE)
  if (is.null(value) || !nzchar(as.character(value)[[1L]])) {
    route <- .lity_model_route(model)
    if (identical(route$mode, "pred")) return("Direct $PRED model")
    advan <- as.integer(model$ADVAN %||% NA_integer_)
    trans <- as.integer(model$TRANS %||% NA_integer_)
    value <- if (is.finite(advan) && advan == 1L) {
      "One-compartment IV PK"
    } else if (is.finite(advan) && advan == 2L) {
      "One-compartment oral PK"
    } else if (is.finite(advan) && advan == 3L) {
      "Two-compartment IV PK"
    } else if (is.finite(advan) && advan == 4L) {
      "Two-compartment oral PK"
    } else if (is.finite(advan) && advan %in% c(7L, 11L)) {
      "Three-compartment IV PK"
    } else if (is.finite(advan) && advan == 12L) {
      "Three-compartment oral PK"
    } else if (is.finite(advan)) {
      paste0("ADVAN", advan, if (is.finite(trans)) paste0(" / TRANS", trans) else "", " model")
    } else fallback
  }
  as.character(value)[[1L]]
}

.lity_parameter_rows <- function(model) {
  rows <- list()
  theta <- model$THETAS %||% data.frame()
  if (nrow(theta)) {
    rows <- c(rows, lapply(seq_len(nrow(theta)), function(i) list(
      type = "THETA", name = paste0("THETA(", i, ")"),
      index = as.integer(i), row = as.integer(i), col = as.integer(i),
      value = as.numeric(theta$Value[[i]]),
      lower = as.numeric(theta$LOWER[[i]] %||% NA_real_),
      upper = as.numeric(theta$UPPER[[i]] %||% NA_real_),
      fixed = isTRUE(theta$FIX[[i]])
    )))
  }
  omega <- model$OMEGAS %||% data.frame()
  if (nrow(omega)) {
    rows <- c(rows, lapply(seq_len(nrow(omega)), function(i) {
      row <- as.integer(omega$ROW[[i]] %||% i)
      col <- as.integer(omega$COL[[i]] %||% row)
      list(type = "OMEGA", name = paste0("OMEGA(", row, ",", col, ")"),
           index = as.integer(i), row = row, col = col,
           value = as.numeric(omega$Value[[i]]), lower = NA_real_,
           upper = NA_real_, fixed = isTRUE(omega$FIX[[i]]))
    }))
  }
  sigma <- model$SIGMAS %||% data.frame()
  if (nrow(sigma)) {
    rows <- c(rows, lapply(seq_len(nrow(sigma)), function(i) list(
      type = "SIGMA", name = paste0("SIGMA(", i, ")"),
      index = as.integer(i), row = as.integer(i), col = as.integer(i),
      value = as.numeric(sigma$Value[[i]]), lower = NA_real_,
      upper = NA_real_, fixed = isTRUE(sigma$FIX[[i]])
    )))
  }
  rows
}

.lity_model_family <- function(model) {
  if (!is.null(model$HMM_CONFIG)) return("Hidden Markov")
  outcomes <- model$OUTCOMES %||% list()
  families <- unique(vapply(outcomes, function(x) {
    as.character(x$family %||% "")
  }, character(1)))
  families <- families[nzchar(families)]
  if (length(families)) return(paste(families, collapse = ", "))
  if (isTRUE(model$USE_ODE)) return("ODE")
  if (nzchar(as.character(model$DES %||% ""))) return("Differential equation")
  "Continuous PK/PD"
}

.lity_model_diagram <- function(model) {
  graph <- model$GRAPH %||% list()
  compartments <- graph$compartments
  if (!is.data.frame(compartments) || !nrow(compartments)) {
    states <- unique(c(
      suppressWarnings(as.integer(model$DOSECMP %||% 1L)),
      suppressWarnings(as.integer(model$OBSCMP %||% 1L)),
      suppressWarnings(as.integer(model$n_state %||% 1L))
    ))
    count <- max(states[is.finite(states)], 1L)
    compartments <- data.frame(
      id = seq_len(count), name = paste("Compartment", seq_len(count)),
      state = paste0("A", seq_len(count)), stringsAsFactors = FALSE
    )
  }
  compartment_rows <- lapply(seq_len(nrow(compartments)), function(i) list(
    id = as.integer(compartments$id[[i]] %||% i),
    name = as.character(compartments$name[[i]] %||% paste("Compartment", i)),
    state = as.character(compartments$state[[i]] %||% paste0("A", i)),
    dose = identical(as.integer(compartments$id[[i]] %||% i),
                     as.integer(model$DOSECMP %||% 1L)),
    observe = identical(as.integer(compartments$id[[i]] %||% i),
                        as.integer(model$OBSCMP %||% 1L))
  ))
  flows <- graph$flows %||% graph$edges %||% data.frame()
  flow_rows <- if (is.data.frame(flows) && nrow(flows)) {
    lapply(seq_len(nrow(flows)), function(i) list(
      from = as.integer(flows$from[[i]] %||% flows$source[[i]] %||% NA_integer_),
      to = as.integer(flows$to[[i]] %||% flows$target[[i]] %||% NA_integer_),
      parameter = as.character(flows$parameter[[i]] %||% flows$label[[i]] %||% "")
    ))
  } else list()
  list(compartments = compartment_rows, flows = flow_rows,
       source = as.character(graph$source %||% "model"))
}

.lity_model_detail <- function(model, provenance = NULL) {
  provenance <- provenance %||%
    attr(model, "liberation_provenance", exact = TRUE) %||%
    attr(model, "library_provenance", exact = TRUE) %||%
    list(source = "Built-in", parameter_source = "template values")
  source <- as.character(provenance$source %||%
    if (!is.null(provenance$library_id)) "LibeRary" else "Built-in")[[1L]]
  route <- .lity_model_route(model)
  outcome_families <- vapply(
    model$OUTCOMES %||% list(),
    function(outcome) as.character(outcome$family %||% ""),
    character(1)
  )
  generated_ctmc <- any(
    outcome_families == "continuous_time_markov" &
      vapply(
        model$OUTCOMES %||% list(),
        function(outcome) length(outcome$initial %||% numeric()) > 2L,
        logical(1)
      )
  )
  list(
    name = .lity_model_name(model),
    source = source,
    sourceLabel = as.character(provenance$label %||% provenance$library_id %||%
      provenance$template %||% source)[[1L]],
    parameterSource = as.character(provenance$parameter_source %||%
      if (!is.null(provenance$library_id)) "published values" else "template values")[[1L]],
    advan = as.integer(model$ADVAN %||% NA_integer_),
    trans = as.integer(model$TRANS %||% NA_integer_),
    predMode = route$mode,
    typeLabel = route$label,
    typeDescription = route$description,
    family = .lity_model_family(model),
    doseCmt = as.integer(model$DOSECMP %||% 1L),
    observationCmt = as.integer(model$OBSCMP %||% 1L),
    covariates = as.character(model$COVARIATES %||% character()),
    outcomes = .lity_model_outcomes(model),
    parameters = .lity_parameter_rows(model),
    diagram = .lity_model_diagram(model),
    code = list(
      pk = as.character(model$PK_SOURCE %||% model$PRED %||% ""),
      pred = as.character(model$PRED_SOURCE %||% ""),
      des = as.character(model$DES %||% ""),
      error = as.character(model$ERROR %||% "")
    ),
    editor = list(
      name = .lity_model_name(model),
      predMode = route$mode,
      pk = as.character(model$PK_SOURCE %||% model$PRED %||% ""),
      pred = as.character(model$PRED_SOURCE %||% ""),
      des = as.character(model$DES %||% ""),
      error = as.character(model$ERROR %||% ""),
      errorEditable = !generated_ctmc,
      parameters = .lity_parameter_rows(model)
    ),
    hash = .lity_hash(model),
    provenance = provenance
  )
}
