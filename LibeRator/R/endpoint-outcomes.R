# Deterministic endpoint outcome summaries for reports and presentation.
.lator_endpoint_target_text <- function(endpoint) {
  endpoint <- lator_endpoint_validate(endpoint)
  unit <- trimws(as.character(endpoint$unit %||% ""))
  with_unit <- function(text) {
    paste0(text, if (nzchar(unit)) paste0(" ", unit) else "")
  }
  number <- function(value) {
    format(
      as.numeric(value), trim = TRUE, scientific = FALSE,
      digits = 6
    )
  }
  range_text <- function(lower, upper) {
    with_unit(paste0(number(lower), " \u2013 ", number(upper)))
  }
  if (endpoint$kind %in%
      c("therapeutic_range", "trough_range", "auc_range")) {
    return(range_text(endpoint$rules$lower, endpoint$rules$upper))
  }
  if (endpoint$kind == "auc_mic_range") {
    result <- range_text(endpoint$rules$lower, endpoint$rules$upper)
    if (!is.null(endpoint$rules$safety_auc_upper)) {
      result <- paste0(
        result, "; absolute AUC \u2264 ",
        number(endpoint$rules$safety_auc_upper)
      )
    }
    return(result)
  }
  if (endpoint$kind == "peak_mic_safety") {
    result <- paste0(
      endpoint$rules$efficacy_metric, " \u2265 ",
      number(endpoint$rules$efficacy_lower)
    )
    if (!is.null(endpoint$rules$efficacy_upper)) {
      result <- paste0(
        result, " and \u2264 ", number(endpoint$rules$efficacy_upper)
      )
    }
    return(paste0(
      result, "; trough \u2264 ", number(endpoint$rules$trough_upper)
    ))
  }
  if (endpoint$kind == "fraction_time_above_threshold") {
    return(paste0(
      "\u2265 ", number(100 * endpoint$rules$target_fraction),
      "% of interval above ",
      number(endpoint$rules$threshold_multiplier), "\u00d7 MIC"
    ))
  }
  if (endpoint$kind == "time_in_range") {
    return(paste0(
      "\u2265 ", number(100 * endpoint$rules$target_fraction),
      "% within ", number(endpoint$rules$lower), " \u2013 ",
      number(endpoint$rules$upper)
    ))
  }
  if (endpoint$kind == "pre_event_target") {
    return(paste(
      nrow(endpoint$rules$targets), "protocol-defined pre-event window(s)"
    ))
  }
  if (endpoint$kind == "timed_thresholds") {
    return(paste(
      nrow(endpoint$rules$targets), "protocol-defined timed threshold(s)"
    ))
  }
  "Versioned custom target"
}

.lator_endpoint_outcome_summary <- function(
    endpoint, evaluation, probs = c(0.05, 0.5, 0.95)) {
  endpoint <- lator_endpoint_validate(endpoint)
  probs <- as.numeric(probs)
  if (length(probs) != 3L || any(!is.finite(probs)) ||
      any(probs <= 0 | probs >= 1) || any(diff(probs) <= 0)) {
    .lator_stop(
      "`probs` must contain three increasing probabilities between zero and one."
    )
  }
  one <- function(definition, item, component = NULL) {
    metrics <- suppressWarnings(as.numeric(item$results$metric))
    metrics <- metrics[is.finite(metrics)]
    quantiles <- if (length(metrics)) {
      stats::quantile(
        metrics, probs = probs, names = FALSE, type = 8, na.rm = TRUE
      )
    } else rep(NA_real_, 3L)
    fraction <- definition$kind %in%
      c("fraction_time_above_threshold", "time_in_range")
    scale <- if (fraction) 100 else 1
    component <- component %||% list()
    probability <- as.numeric(
      component$attainment_probability %||%
        item$attainment_probability %||% NA_real_
    )
    hard <- isTRUE(component$hard_constraint)
    data.frame(
      component_id = as.character(
        component$component_id %||%
          paste(definition$id, definition$version, sep = "@")
      ),
      endpoint_id = definition$id,
      endpoint_version = definition$version,
      name = definition$name,
      role = as.character(component$role %||% "primary"),
      metric = definition$metric,
      display_unit = if (fraction) "%" else definition$unit,
      display_scale = scale,
      lower = unname(quantiles[[1L]]) * scale,
      median = unname(quantiles[[2L]]) * scale,
      upper = unname(quantiles[[3L]]) * scale,
      lower_probability = probs[[1L]],
      upper_probability = probs[[3L]],
      target = .lator_endpoint_target_text(definition),
      attainment_probability = probability,
      hard_constraint = hard,
      minimum_attainment = if (hard) {
        as.numeric(component$minimum_attainment)
      } else NA_real_,
      constraint_pass = if (hard) {
        isTRUE(component$constraint_pass)
      } else TRUE,
      weight = as.numeric(component$weight %||% 1),
      normalized_weight = as.numeric(component$normalized_weight %||% 1),
      stringsAsFactors = FALSE
    )
  }
  if (!identical(endpoint$kind, "multi_endpoint")) {
    return(one(endpoint, evaluation))
  }
  summaries <- evaluation$components
  if (!is.data.frame(summaries) || nrow(summaries) !=
      length(endpoint$rules$components)) {
    .lator_stop("Multi-endpoint evaluation component summaries are unavailable.")
  }
  do.call(rbind, lapply(seq_along(endpoint$rules$components), function(index) {
    component <- endpoint$rules$components[[index]]
    component_id <- component$component_id
    component_summary <- as.list(summaries[
      match(component_id, summaries$component_id), , drop = FALSE
    ])
    item <- evaluation$component_evaluations[[component_id]] %||% NULL
    if (is.null(item)) {
      rows <- evaluation$component_results[
        evaluation$component_results$component_id == component_id,
        , drop = FALSE
      ]
      item <- list(
        results = rows,
        attainment_probability = component_summary$attainment_probability
      )
    }
    one(component$endpoint, item, component_summary)
  }))
}
