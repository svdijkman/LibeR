# Extracted-model conversion and variance/parameter convention mapping.
# This layer does not publish or version catalogue entries.
.library_template_spec <- function(advan) {
  switch(as.character(advan),
    `1` = list(trans = 2L, values = c(5, 50), names = c("CL", "V"), eta = 2L,
      pred = c("CL = THETA(1) * exp(ETA(1))", "V = THETA(2) * exp(ETA(2))", "S1 = V")),
    `2` = list(trans = 2L, values = c(1, 5, 50), names = c("KA", "CL", "V"), eta = 3L,
      pred = c("KA = THETA(1) * exp(ETA(1))", "CL = THETA(2) * exp(ETA(2))", "V = THETA(3) * exp(ETA(3))", "S2 = V")),
    `3` = list(trans = 4L, values = c(5, 30, 8, 70), names = c("CL", "V1", "Q", "V2"), eta = 2L,
      pred = c("CL = THETA(1) * exp(ETA(1))", "V1 = THETA(2) * exp(ETA(2))", "Q = THETA(3)", "V2 = THETA(4)", "S1 = V1")),
    `4` = list(trans = 4L, values = c(1, 5, 30, 8, 70), names = c("KA", "CL", "V1", "Q", "V2"), eta = 3L,
      pred = c("KA = THETA(1) * exp(ETA(1))", "CL = THETA(2) * exp(ETA(2))", "V1 = THETA(3) * exp(ETA(3))", "Q = THETA(4)", "V2 = THETA(5)", "S2 = V1")),
    `11` = list(trans = 4L, values = c(5, 20, 8, 40, 4, 80), names = c("CL", "V1", "Q2", "V2", "Q3", "V3"), eta = 2L,
      pred = c("CL = THETA(1) * exp(ETA(1))", "V1 = THETA(2) * exp(ETA(2))", "Q2 = THETA(3)", "V2 = THETA(4)", "Q3 = THETA(5)", "V3 = THETA(6)", "S1 = V1")),
    `12` = list(trans = 4L, values = c(1, 5, 20, 8, 40, 4, 80), names = c("KA", "CL", "V1", "Q2", "V2", "Q3", "V3"), eta = 3L,
      pred = c("KA = THETA(1) * exp(ETA(1))", "CL = THETA(2) * exp(ETA(2))", "V1 = THETA(3) * exp(ETA(3))", "Q2 = THETA(4)", "V2 = THETA(5)", "Q3 = THETA(6)", "V3 = THETA(7)", "S2 = V1")),
    NULL)
}

.library_metric_name <- function(value, default = "unknown") {
  value <- tolower(trimws(as.character(value %||% default)[[1L]]))
  value <- gsub("[^a-z0-9]+", "_", value)
  value <- gsub("^_|_$", "", value)
  if (nzchar(value)) value else default
}

.library_numeric_value <- function(value) {
  value <- suppressWarnings(as.numeric(value %||% NA_real_))
  if (length(value) && is.finite(value[[1L]])) value[[1L]] else NA_real_
}

.library_omega_variance <- function(item, typical = NA_real_, template_log_normal = TRUE) {
  description <- paste(as.character(item$description %||% ""),
                       as.character(item$parameter %||% ""))
  reported <- .library_numeric_value(item$reported_value)
  converted <- .library_numeric_value(item$value)
  metric <- .library_metric_name(item$reported_metric)
  distribution <- .library_metric_name(item$eta_distribution)
  expression <- tolower(as.character(item$eta_expression %||% "")[[1L]])
  metric_inferred <- FALSE
  distribution_inferred <- FALSE

  if (distribution %in% c("unknown", "")) {
    if (grepl("exp\\s*\\([^)]*eta", expression)) distribution <- "log_normal"
    else if (grepl("[+].*eta", expression)) distribution <- "normal"
    else if (isTRUE(template_log_normal)) distribution <- "log_normal"
    if (distribution != "unknown") distribution_inferred <- TRUE
  }

  raw <- if (is.finite(reported)) reported else converted
  if (!is.finite(raw) || raw < 0) {
    return(list(value = NA_real_, supported = FALSE, review = TRUE,
                metric = metric, distribution = distribution,
                note = "No usable variability value was reported."))
  }
  # Never infer a variability scale from magnitude or prose. A runnable but
  # incorrectly scaled OMEGA is more dangerous than an explicit unresolved
  # field, so only schema-declared reported_metric values are converted.

  value <- switch(metric,
    variance = raw,
    sd = raw^2,
    approximate_cv_percent = (raw / 100)^2,
    cv_fraction = {
      if (distribution == "log_normal") log1p(raw^2)
      else if (distribution == "normal" && is.finite(typical)) (typical * raw)^2
      else NA_real_
    },
    cv_percent = {
      fraction <- raw / 100
      if (distribution == "log_normal") log1p(fraction^2)
      else if (distribution == "normal" && is.finite(typical)) (typical * fraction)^2
      else NA_real_
    },
    NA_real_
  )
  supported <- is.finite(value) && value >= 0
  method <- switch(metric,
    variance = "used reported NONMEM variance",
    sd = "squared the reported ETA standard deviation",
    approximate_cv_percent = "used (CV/100)^2 as explicitly reported",
    cv_fraction = if (distribution == "log_normal") "used log(1+CV^2) for an exponential ETA" else "converted CV to absolute SD using TVP, then squared",
    cv_percent = if (distribution == "log_normal") "used log(1+(CV/100)^2) for an exponential ETA" else "converted CV% to absolute SD using TVP, then squared",
    "could not determine the variability metric"
  )
  list(
    value = value, supported = supported,
    review = !supported || metric_inferred || distribution_inferred || distribution %in% c("other", "unknown"),
    metric = metric, distribution = distribution,
    note = paste0(method,
                  if (metric_inferred) "; metric inferred from context" else "",
                  if (distribution_inferred) "; ETA distribution inferred from generated parameterization" else "")
  )
}

.library_sigma_variance <- function(item) {
  description <- paste(as.character(item$description %||% ""),
                       as.character(item$error_model %||% ""))
  reported <- .library_numeric_value(item$reported_value)
  converted <- .library_numeric_value(item$value)
  metric <- .library_metric_name(item$reported_metric)
  metric_inferred <- FALSE
  raw <- if (is.finite(reported)) reported else converted
  if (!is.finite(raw) || raw < 0) {
    return(list(value = NA_real_, supported = FALSE, review = TRUE, metric = metric,
                note = "No usable residual-variability value was reported."))
  }
  # As for OMEGA, residual-error scale must be explicit in reported_metric.
  value <- switch(metric,
    variance = raw,
    sd = raw^2,
    cv_fraction = raw^2,
    cv_percent = (raw / 100)^2,
    NA_real_
  )
  supported <- is.finite(value) && value >= 0
  method <- switch(metric,
    variance = "used reported NONMEM variance",
    sd = "squared the reported residual standard deviation",
    cv_fraction = "squared the reported proportional CV fraction",
    cv_percent = "used (CV/100)^2 for proportional residual error",
    "could not determine the residual-variability metric"
  )
  list(value = value, supported = supported,
       review = !supported || metric_inferred, metric = metric,
       note = paste0(method, if (metric_inferred) "; metric inferred from context" else ""))
}

.library_covariance_value <- function(item, variances) {
  reported <- .library_numeric_value(item$reported_value)
  converted <- .library_numeric_value(item$value)
  metric <- .library_metric_name(item$reported_metric)
  raw <- if (is.finite(reported)) reported else converted
  row <- suppressWarnings(as.integer(item$row_eta %||% NA_integer_))
  col <- suppressWarnings(as.integer(item$col_eta %||% NA_integer_))
  inferred <- FALSE
  if (metric == "correlation" && is.finite(raw) && abs(raw) > 1 && abs(raw) <= 100) {
    raw <- raw / 100
    inferred <- TRUE
  }
  value <- if (metric == "correlation" && is.finite(raw) && abs(raw) <= 1 &&
               is.finite(row) && is.finite(col) && row <= length(variances) && col <= length(variances) &&
               is.finite(variances[[row]]) && is.finite(variances[[col]])) {
    raw * sqrt(variances[[row]] * variances[[col]])
  } else if (metric == "covariance") raw else NA_real_
  list(row = row, col = col, value = value, supported = is.finite(value),
       review = inferred || !is.finite(value), metric = metric,
       note = if (metric == "correlation") "converted correlation to covariance" else "used reported covariance")
}

#' Map extracted evidence to a reviewable NONMEM control stream
#'
#' Only established LibeRation templates (ADVAN1-4/11/12) are generated. Any
#' missing structural or parameter evidence is explicitly recorded in the
#' `mapping` attribute and the resulting catalogue entry cannot be promoted to
#' validated status without review.
#' @param extraction Parsed extraction list.
#' @param metadata Optional publication metadata.
#' @return Character control stream with a `mapping` attribute.
#' @export
ingest_map_to_ctl <- function(extraction, metadata = NULL) {
  meta <- if (is.null(metadata)) list(title = extraction$title %||% "Literature model") else ingest_coalesce_metadata(metadata)
  sm <- extraction$structural_model %||% list()
  implementations <- sm$implementations %||% list()
  implementation <- if (is.list(implementations) && length(implementations) && is.list(implementations[[1L]])) implementations[[1L]] else list()
  advan <- as.integer(.library_semantic_number(implementation$advan %||% sm$advan) %||% NA_integer_)
  inferred <- !identical(implementation$status %||% if (is.finite(advan)) "reported" else "unresolved", "reported")
  if (!is.finite(advan)) {
    ncomp <- as.integer(.library_semantic_number(sm$compartments) %||% NA_integer_)
    oral <- tolower(.library_semantic_scalar(extraction$route)) %in% c("oral", "po", "per os")
    advan <- if (is.finite(ncomp) && ncomp == 1L) {
      if (oral) 2L else 1L
    } else if (is.finite(ncomp) && ncomp == 2L) {
      if (oral) 4L else 3L
    } else NA_integer_
    inferred <- is.finite(advan)
  }
  spec <- if (is.finite(advan)) .library_template_spec(advan) else NULL
  if (is.null(spec)) {
    advan <- 2L; spec <- .library_template_spec(advan); inferred <- TRUE
  }
  trans <- as.integer(.library_semantic_number(implementation$trans %||% sm$trans %||% spec$trans) %||% NA_integer_)
  if (!is.finite(trans)) trans <- spec$trans
  extracted <- extraction$parameters$theta %||% list()
  values <- spec$values
  names <- spec$names
  supported <- logical(length(values))
  for (i in seq_along(values)) {
    if (i <= length(extracted)) {
      candidate <- suppressWarnings(as.numeric(extracted[[i]]$typical %||% NA_real_))
      if (is.finite(candidate) && candidate > 0) {
        values[[i]] <- candidate; supported[[i]] <- TRUE
      }
      label <- trimws(as.character(extracted[[i]]$name %||% ""))
      if (nzchar(label)) names[[i]] <- gsub("[^A-Za-z0-9_.-]", "_", label)
    }
  }
  theta_lines <- vapply(seq_along(values), function(i) {
    lower <- max(0, values[[i]] / 1000)
    upper <- values[[i]] * 1000
    sprintf(" (%s, %s, %s) ; %s%s", format(lower, digits = 12), format(values[[i]], digits = 12),
            format(upper, digits = 12), names[[i]], if (supported[[i]]) "" else " [GENERATED DEFAULT]")
  }, character(1))
  omega <- extraction$parameters$omega %||% list()
  omega_values <- rep(0.1, spec$eta)
  omega_supported <- rep(FALSE, spec$eta)
  omega_conversions <- vector("list", spec$eta)
  for (i in seq_along(omega)) {
    eta_index <- suppressWarnings(as.integer(omega[[i]]$eta_index %||% i))
    if (!is.finite(eta_index) || eta_index < 1L || eta_index > spec$eta) next
    theta_index <- min(eta_index, length(values))
    conversion <- .library_omega_variance(
      omega[[i]], typical = values[[theta_index]], template_log_normal = TRUE
    )
    omega_conversions[[eta_index]] <- conversion
    if (isTRUE(conversion$supported)) {
      omega_values[[eta_index]] <- conversion$value
      omega_supported[[eta_index]] <- TRUE
    }
  }
  sigma <- extraction$parameters$sigma %||% list()
  sigma_values <- rep(0.05, max(1L, length(sigma)))
  sigma_supported <- rep(FALSE, length(sigma_values))
  sigma_conversions <- vector("list", length(sigma_values))
  if (length(sigma)) {
    for (i in seq_along(sigma)) {
      conversion <- .library_sigma_variance(sigma[[i]])
      sigma_conversions[[i]] <- conversion
      if (isTRUE(conversion$supported)) {
        sigma_values[[i]] <- conversion$value
        sigma_supported[[i]] <- TRUE
      }
    }
  }
  covariance <- extraction$parameters$omega_covariance %||% list()
  covariance_conversions <- lapply(covariance, .library_covariance_value, variances = omega_values)
  covariance_matrix <- diag(omega_values, nrow = length(omega_values))
  covariance_supported <- matrix(FALSE, nrow = length(omega_values), ncol = length(omega_values))
  diag(covariance_supported) <- omega_supported
  for (conversion in covariance_conversions) {
    if (!isTRUE(conversion$supported) || conversion$row < 1L || conversion$col < 1L ||
        conversion$row > nrow(covariance_matrix) || conversion$col > ncol(covariance_matrix) ||
        conversion$row == conversion$col) next
    covariance_matrix[conversion$row, conversion$col] <- conversion$value
    covariance_matrix[conversion$col, conversion$row] <- conversion$value
    covariance_supported[conversion$row, conversion$col] <- TRUE
    covariance_supported[conversion$col, conversion$row] <- TRUE
  }
  use_omega_block <- length(covariance) > 0L
  omega_lines <- if (use_omega_block) {
    vapply(seq_len(nrow(covariance_matrix)), function(i) {
      paste(" ", paste(format(covariance_matrix[i, seq_len(i)], digits = 12), collapse = " "))
    }, character(1))
  } else paste0(" ", format(omega_values, digits = 12))
  omega_record <- if (use_omega_block) {
    sprintf("$OMEGA BLOCK(%d)", nrow(covariance_matrix))
  } else {
    "$OMEGA"
  }
  pk_lines <- spec$pred
  for (i in seq_along(omega_conversions)) {
    conversion <- omega_conversions[[i]]
    if (!is.null(conversion) && identical(conversion$distribution, "normal")) {
      pk_lines <- gsub(paste0(" * exp(ETA(", i, "))"), paste0(" + ETA(", i, ")"),
                       pk_lines, fixed = TRUE)
    }
  }
  unmapped_theta <- if (length(extracted) > length(values)) {
    vapply(extracted[(length(values) + 1L):length(extracted)], function(x) {
      as.character(x$name %||% "unnamed parameter")[[1L]]
    }, character(1))
  } else character()
  variability_defaults <- c(
    sprintf("OMEGA(%d)", which(!omega_supported)),
    sprintf("SIGMA(%d)", which(!sigma_supported)),
    if (use_omega_block) {
      missing_cov <- which(lower.tri(covariance_supported) & !covariance_supported, arr.ind = TRUE)
      if (nrow(missing_cov)) sprintf("OMEGA(%d,%d)", missing_cov[, 1L], missing_cov[, 2L]) else character()
    } else character()
  )
  residual <- trimws(as.character(extraction$residual_error %||% ""))
  if (!nzchar(residual) || !grepl("\\bY\\s*=", residual, ignore.case = TRUE)) residual <- "Y = F * (1 + ERR(1))"
  title <- gsub("[\r\n]+", " ", substr(meta$title %||% extraction$title %||% "Literature model", 1L, 180L))
  ctl <- c(
    paste("$PROBLEM", title), sprintf("$SUBROUTINES ADVAN%d TRANS%d", advan, trans),
    "$INPUT ID TIME EVID AMT RATE II SS CMT DV MDV", "$DATA literature.csv IGNORE=@",
    "$THETA", theta_lines, omega_record, omega_lines,
    "$SIGMA", paste0(" ", format(sigma_values, digits = 12)), "$PK", pk_lines,
    "$ERROR", residual, "",
    paste0("; LibeRary generated review draft; evidence confidence ", extraction$confidence$overall %||% 0),
    "; Generated defaults are modelling suggestions, not reported publication values.",
    vapply(which(!vapply(omega_conversions, is.null, logical(1))), function(i) {
      paste0("; OMEGA(", i, "): ", omega_conversions[[i]]$note)
    }, character(1)),
    vapply(which(!vapply(sigma_conversions, is.null, logical(1))), function(i) {
      paste0("; SIGMA(", i, "): ", sigma_conversions[[i]]$note)
    }, character(1)),
    if (length(unmapped_theta)) paste0("; REVIEW REQUIRED: unmapped extracted THETA values: ", paste(unmapped_theta, collapse = ", ")) else NULL,
    if (length(variability_defaults)) paste0("; REVIEW REQUIRED: variability scale unresolved; defaults used for ", paste(variability_defaults, collapse = ", ")) else NULL
  )
  validation <- NULL
  if (requireNamespace("LibeRation", quietly = TRUE)) {
    validation <- tryCatch({ LibeRation::nm_control_read(ctl, strict = TRUE); NULL }, error = conditionMessage)
  }
  generated_defaults <- c(names[!supported], variability_defaults)
  variability_review <- any(vapply(c(omega_conversions, sigma_conversions, covariance_conversions),
                                   function(x) !is.null(x) && isTRUE(x$review), logical(1)))
  attr(ctl, "mapping") <- list(
    advan = advan, trans = trans, structure_inferred = inferred,
    implementation = implementation,
    generated_defaults = generated_defaults,
    unmapped_theta = unmapped_theta,
    omega_conversions = omega_conversions,
    sigma_conversions = sigma_conversions,
    covariance_conversions = covariance_conversions,
    eta_distributions = vapply(omega_conversions, function(x) x$distribution %||% "unknown", character(1)),
    validation_error = validation,
    review_required = inferred || isTRUE(implementation$review_required) || any(!supported) || length(variability_defaults) > 0L ||
      length(unmapped_theta) > 0L || variability_review || !is.null(validation)
  )
  ctl
}
