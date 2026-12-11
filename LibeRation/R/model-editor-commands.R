# Model-editor command conversion and parameter reconciliation. Uses the single
# nm_model compiler contract, independent of the presentation implementation.
.liber_parameter_table_update <- function(table, values, label) {
  if (is.null(values)) return(table)
  if (is.data.frame(values)) {
    values <- lapply(seq_len(nrow(values)), function(i) as.list(values[i, , drop = FALSE]))
  }
  number_or <- function(value, default) {
    output <- suppressWarnings(as.numeric(value))
    if (length(output) != 1L || is.na(output) || !is.finite(output)) default else output
  }
  if (identical(label, "OMEGA")) {
    if (!length(values)) return(table[0L, , drop = FALSE])
    rows <- lapply(seq_along(values), function(i) {
      value <- values[[i]]
      data.frame(
        OMEGA = i,
        Value = number_or(value$Value, if (i <= nrow(table)) table$Value[[i]] else 0.1),
        FIX = isTRUE(value$FIX),
        ROW = as.integer(value$ROW %||% value$OMEGA %||% i),
        COL = as.integer(value$COL %||% value$OMEGA %||% i),
        stringsAsFactors = FALSE
      )
    })
    return(do.call(rbind, rows))
  }
  if (!length(values)) {
    return(if (identical(label, "THETA")) {
      data.frame(THETA = integer(), Value = numeric(), FIX = logical(),
                 LOWER = numeric(), UPPER = numeric())
    } else {
      data.frame(SIGMA = integer(), Value = numeric(), FIX = logical())
    })
  }
  rows <- lapply(seq_along(values), function(i) {
    value <- values[[i]]
    initial <- if (i <= nrow(table)) table$Value[[i]] else
      if (identical(label, "THETA")) 1 else 0.1
    output <- data.frame(
      INDEX = i, Value = number_or(value$Value, initial),
      FIX = isTRUE(value$FIX), stringsAsFactors = FALSE
    )
    names(output)[[1L]] <- label
    if (identical(label, "THETA")) {
      output$LOWER <- number_or(value$LOWER, NA_real_)
      output$UPPER <- number_or(value$UPPER, NA_real_)
    }
    output
  })
  do.call(rbind, rows)
}

.liber_code_reference_max <- function(code, functions) {
  code <- paste(as.character(code %||% ""), collapse = "\n")
  code <- gsub("(?s)/\\*.*?\\*/", " ", code, perl = TRUE)
  code <- gsub("(?m)//.*$|#.*$", " ", code, perl = TRUE)
  pattern <- paste0(
    "(?i)\\b(?:", paste(functions, collapse = "|"),
    ")\\s*\\(\\s*([1-9][0-9]*)\\s*\\)"
  )
  matches <- regmatches(code, gregexpr(pattern, code, perl = TRUE))[[1L]]
  if (!length(matches)) return(0L)
  indices <- suppressWarnings(as.integer(sub(pattern, "\\1", matches, perl = TRUE)))
  if (!length(indices) || all(is.na(indices))) 0L else max(indices, na.rm = TRUE)
}

.liber_model_parameter_requirements <- function(arguments) {
  fields <- c("PRED", "DES", "ALG", "ERROR")
  if (identical(arguments$PRED_MODE %||% "pk", "pk_pred")) {
    fields <- c(fields, "PRED_SOURCE")
  }
  code <- unname(unlist(arguments[fields], use.names = FALSE))
  list(
    theta = .liber_code_reference_max(code, "THETA"),
    eta = .liber_code_reference_max(code, "ETA"),
    sigma = .liber_code_reference_max(code, c("ERR", "EPS", "SIGMA"))
  )
}

.liber_parameter_table_ensure <- function(table, count, label) {
  count <- max(nrow(table), as.integer(count %||% 0L))
  if (count <= 0L) return(.liber_parameter_table_update(table, list(), label))
  values <- rep(if (identical(label, "THETA")) 1 else 0.1, count)
  fixed <- rep(FALSE, count)
  if (nrow(table)) {
    values[seq_len(nrow(table))] <- table$Value
    fixed[seq_len(nrow(table))] <- table$FIX
  }
  output <- data.frame(INDEX = seq_len(count), Value = values, FIX = fixed,
                       stringsAsFactors = FALSE)
  names(output)[[1L]] <- label
  if (identical(label, "THETA")) {
    output$LOWER <- output$UPPER <- NA_real_
    if (nrow(table)) {
      if ("LOWER" %in% names(table)) output$LOWER[seq_len(nrow(table))] <- table$LOWER
      if ("UPPER" %in% names(table)) output$UPPER[seq_len(nrow(table))] <- table$UPPER
    }
  }
  output
}

.liber_omega_table_ensure <- function(table, count, structure = "diagonal") {
  count <- max(.nm_n_eta(table), as.integer(count %||% 0L))
  if (count <= 0L) {
    return(data.frame(OMEGA = integer(), Value = numeric(), FIX = logical(),
                      ROW = integer(), COL = integer()))
  }
  positions <- if (identical(structure, "full")) {
    do.call(rbind, lapply(seq_len(count), function(row) {
      data.frame(ROW = row, COL = seq_len(row))
    }))
  } else data.frame(ROW = seq_len(count), COL = seq_len(count))
  output <- data.frame(
    OMEGA = seq_len(nrow(positions)),
    Value = ifelse(positions$ROW == positions$COL, 0.1, 0),
    FIX = FALSE, ROW = positions$ROW, COL = positions$COL,
    stringsAsFactors = FALSE
  )
  if (nrow(table)) {
    existing <- match(
      paste(output$ROW, output$COL, sep = ":"),
      paste(table$ROW, table$COL, sep = ":")
    )
    keep <- which(!is.na(existing))
    output$Value[keep] <- table$Value[existing[keep]]
    output$FIX[keep] <- table$FIX[existing[keep]]
  }
  output
}

.liber_prior_table_update <- function(values) {
  if (is.null(values) || !length(values)) return(NULL)
  if (is.data.frame(values)) {
    values <- lapply(seq_len(nrow(values)), function(i) as.list(values[i, , drop = FALSE]))
  }
  number_or <- function(value, default) {
    output <- suppressWarnings(as.numeric(value))
    if (length(output) != 1L || is.na(output)) default else output
  }
  rows <- lapply(values, function(value) {
    nm_prior(
      parameter = as.character(value$parameter %||% ""),
      distribution = as.character(value$distribution %||% "normal"),
      mean = number_or(value$mean, 0), sd = number_or(value$sd, 1),
      shape = number_or(value$shape, NA_real_),
      rate = number_or(value$rate, NA_real_)
    )
  })
  do.call(rbind, rows)
}

.liber_model_from_event <- function(model, event) {
  if (inherits(model, "NMEngine")) model <- model$model
  if (!inherits(model, "nm_model")) .nm_stop("Load a model before editing it.")
  arguments <- model[intersect(names(model), names(formals(nm_model)))]
  old_advan <- model$ADVAN
  pred_mode <- as.character(event$pred_mode %||% model$PRED_MODE %||% "pk")[[1L]]
  if (!pred_mode %in% c("pk", "pred", "pk_pred")) {
    .nm_stop("Model definition mode must be 'pk', 'pred', or 'pk_pred'.")
  }
  arguments$ADVAN <- as.integer(event$advan %||% old_advan)
  arguments$TRANS <- as.integer(event$trans %||% model$TRANS)
  pk_source <- as.character(event$pk_source %||% model$PK_SOURCE %||%
    if ((model$PRED_MODE %||% "pk") %in% c("pk", "pk_pred")) model$PRED else "")
  pred_source <- as.character(event$pred_source %||% model$PRED_SOURCE %||%
    if (identical(model$PRED_MODE %||% "pk", "pred")) model$PRED else "")
  legacy_event_source <- event[["pred", exact = TRUE]]
  if (!is.null(legacy_event_source)) {
    if (pred_mode %in% c("pk", "pk_pred") &&
        is.null(event[["pk_source", exact = TRUE]])) {
      pk_source <- as.character(legacy_event_source)
    }
    if (identical(pred_mode, "pred") &&
        is.null(event[["pred_source", exact = TRUE]])) {
      pred_source <- as.character(legacy_event_source)
    }
  }
  arguments$PRED_MODE <- pred_mode
  arguments$PK_SOURCE <- pk_source
  arguments$PRED_SOURCE <- pred_source
  arguments$PRED <- if (identical(pred_mode, "pred")) pred_source else pk_source
  arguments$ERROR <- as.character(event$error %||% model$ERROR)
  arguments$DES <- as.character(event$des %||% model$DES)
  arguments$ALG <- as.character(event$alg %||% model$ALG %||% "")
  arguments$INPUT <- unique(as.character(unlist(event$input %||% model$INPUT)))
  arguments$OUTPUT <- unique(as.character(unlist(event$output %||% model$OUTPUT %||% character())))
  likelihood <- as.list(model$LIK_CONFIG)
  likelihood$version <- NULL
  inferred_error <- .nm_error_type(arguments$ERROR, "auto")
  if (identical(inferred_error, "likelihood")) {
    likelihood$error <- "likelihood"
  } else if (identical(likelihood$error, "likelihood") &&
             !identical(inferred_error, "none")) {
    likelihood$error <- inferred_error
  }
  omega_structure <- as.character(
    event$omega_structure %||% model$LIK_CONFIG$omega %||% "diagonal"
  )[[1L]]
  requirements <- .liber_model_parameter_requirements(arguments)
  arguments$THETAS <- .liber_parameter_table_ensure(
    .liber_parameter_table_update(model$THETAS, event[["theta", exact = TRUE]], "THETA"),
    requirements$theta, "THETA"
  )
  arguments$OMEGAS <- .liber_omega_table_ensure(
    .liber_parameter_table_update(model$OMEGAS, event[["omega", exact = TRUE]], "OMEGA"),
    requirements$eta, omega_structure
  )
  arguments$SIGMAS <- .liber_parameter_table_ensure(
    .liber_parameter_table_update(model$SIGMAS, event[["sigma", exact = TRUE]], "SIGMA"),
    requirements$sigma, "SIGMA"
  )
  likelihood$omega <- omega_structure
  likelihood$priors <- if (is.null(event$priors)) {
    model$LIK_CONFIG$priors
  } else {
    .liber_prior_table_update(event$priors)
  }
  arguments$LIK_CONFIG <- .nm_lik_config(
    likelihood, likelihood$error, as.integer(likelihood$iov %||% model$IOV)
  )
  if (!identical(arguments$ADVAN, old_advan) ||
      !identical(pred_mode, model$PRED_MODE %||% "pk")) {
    arguments$GRAPH <- NULL
  }
  arguments$ERROR_TYPE <- "auto"
  edited <- do.call(nm_model, arguments)
  route_changed_from_direct <- identical(model$PRED_MODE %||% "pk", "pred") &&
    !identical(pred_mode, "pred")
  requested_states <- if (route_changed_from_direct) {
    edited$n_state
  } else {
    as.integer(event$n_state %||% edited$n_state)
  }
  if (edited$ADVAN %in% c(6L, 8L, 9L, 13L:18L) &&
      requested_states != edited$n_state) {
    .nm_stop(
      "The compartment count is derived from $DES. Define DADT(1) through DADT(",
      requested_states, ") to use that count."
    )
  }
  attr(edited, "name") <- trimws(as.character(
    event$problem %||% attr(model, "name", exact = TRUE) %||% "Untitled model"
  ))
  edited
}
