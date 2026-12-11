# Endpoint scoring and numerical evaluation; preserves all reduction orders.
.lator_trapz <- function(time, value) {
  keep <- is.finite(time) & is.finite(value)
  time <- time[keep]; value <- value[keep]
  if (length(time) < 2L) return(NA_real_)
  ordering <- order(time); time <- time[ordering]; value <- value[ordering]
  sum(diff(time) * (value[-length(value)] + value[-1L]) / 2)
}

.lator_nca_auc <- function(time, value) {
  profile <- data.frame(ID = 1L, TIME = as.numeric(time), CONC = as.numeric(value))
  result <- tryCatch(
    LibeRation::nm_nca(
      profile, time = "TIME", concentration = "CONC", id = "ID",
      method = "lin_up_log_down", engine = "native"
    )$results$AUCLAST[[1L]],
    error = function(e) NA_real_
  )
  if (is.finite(result)) result else .lator_trapz(time, value)
}

.lator_time_above <- function(time, concentration, threshold) {
  keep <- is.finite(time) & is.finite(concentration) & is.finite(threshold)
  time <- time[keep]; concentration <- concentration[keep]; threshold <- threshold[keep]
  if (length(time) < 2L || diff(range(time)) <= 0) return(NA_real_)
  ordering <- order(time); time <- time[ordering]
  difference <- concentration[ordering] - threshold[ordering]
  total <- 0
  for (index in seq_len(length(time) - 1L)) {
    duration <- time[index + 1L] - time[index]
    left <- difference[index]; right <- difference[index + 1L]
    fraction <- if (left >= 0 && right >= 0) 1 else if (left < 0 && right < 0) 0 else {
      crossing <- abs(left) / (abs(left) + abs(right))
      if (left >= 0) crossing else 1 - crossing
    }
    total <- total + duration * fraction
  }
  total / diff(range(time))
}

.lator_time_in_range <- function(time, value, lower, upper) {
  lower_line <- rep(lower, length(time))
  upper_line <- rep(upper, length(time))
  max(0, min(1,
    .lator_time_above(time, value, lower_line) -
      .lator_time_above(time, value, upper_line)
  ))
}

.lator_endpoint_covariate <- function(
    patient, name, times, method = "locf", max_age,
    freshness_override = NULL) {
  if (is.null(patient)) .lator_stop("This endpoint requires a patient timeline.")
  resolved <- lator_covariate_at(
    patient, name, times, method = method, max_age = max_age
  )
  if (any(!is.finite(resolved$value))) {
    stale <- resolved$status %in% "stale"
    if (is.null(freshness_override) || !any(stale)) {
      .lator_stop(
        "Required endpoint covariate `", name, "` is unresolved or older than ",
        format(max_age), " hours. Add current evidence or supply an explicit ",
        "audited `freshness_override`."
      )
    }
    if (!is.list(freshness_override)) {
      .lator_stop("`freshness_override` must be a named audit list.")
    }
    actor <- trimws(as.character(freshness_override$actor %||% "")[[1L]])
    reason <- trimws(as.character(freshness_override$reason %||% "")[[1L]])
    if (!nzchar(actor) || !nzchar(reason)) {
      .lator_stop("A freshness override requires non-empty `actor` and `reason` fields.")
    }
    overridden <- lator_covariate_at(
      patient, name, times, method = method, max_age = Inf
    )
    if (any(!is.finite(overridden$value))) {
      .lator_stop("Required endpoint covariate `", name, "` remains unresolved after override.")
    }
    resolved <- overridden
    attr(resolved, "freshness_override") <- list(
      actor = actor, reason = reason,
      recorded_at = .lator_now(), configured_max_age = max_age,
      maximum_source_age = max(resolved$age, na.rm = TRUE),
      source_event_ids = unique(resolved$source_event_id[nzchar(resolved$source_event_id)])
    )
  }
  values <- as.numeric(resolved$value)
  attr(values, "freshness_evidence") <- resolved
  values
}

.lator_prediction_columns <- function(predictions, value_column = NULL) {
  time <- intersect(c("TIME", "time"), names(predictions))[1L]
  if (!is.null(value_column)) {
    value_column <- as.character(value_column)[[1L]]
    if (!value_column %in% names(predictions)) {
      .lator_stop("Requested endpoint prediction column `", value_column, "` is unavailable.")
    }
    value <- value_column
  } else {
    value <- intersect(c("IPRED", "PRED", "DV", "value", "concentration"), names(predictions))[1L]
  }
  if (is.na(time) || is.na(value)) .lator_stop("Predictions require TIME/time and IPRED/PRED/value columns.")
  list(time = time, value = value)
}

.lator_endpoint_combine_evaluations <- function(endpoint, evaluations) {
  endpoint <- lator_endpoint_validate(endpoint)
  components <- endpoint$rules$components
  if (length(evaluations) != length(components)) {
    .lator_stop("Multi-endpoint evaluation count does not match its components.")
  }
  sim_ids <- lapply(evaluations, function(item) {
    as.character(item$results$SIM)
  })
  common <- Reduce(intersect, sim_ids)
  if (!length(common)) {
    .lator_stop("Multi-endpoint components have no common conditional ETA draws.")
  }
  component_ids <- vapply(components, `[[`, character(1), "component_id")
  weights <- vapply(components, `[[`, numeric(1), "weight")
  weights <- weights / sum(weights)
  attained <- score <- metric <- matrix(
    NA_real_, nrow = length(common), ncol = length(components),
    dimnames = list(common, component_ids)
  )
  long <- vector("list", length(components))
  component_summary <- vector("list", length(components))
  for (index in seq_along(components)) {
    evaluation <- evaluations[[index]]
    rows <- evaluation$results[
      match(common, as.character(evaluation$results$SIM)), , drop = FALSE
    ]
    attained[, index] <- as.numeric(as.logical(rows$attained))
    score[, index] <- suppressWarnings(as.numeric(rows$score))
    metric[, index] <- suppressWarnings(as.numeric(rows$metric))
    utility <- exp(-pmax(score[, index], 0))
    utility[!is.finite(utility)] <- 0
    component <- components[[index]]
    minimum <- component$minimum_attainment
    probability <- mean(as.logical(attained[, index]), na.rm = TRUE)
    component_summary[[index]] <- data.frame(
      component_id = component$component_id,
      endpoint_id = component$endpoint$id,
      endpoint_version = component$endpoint$version,
      name = component$endpoint$name,
      role = component$role,
      hard_constraint = component$hard_constraint,
      minimum_attainment = if (component$hard_constraint) minimum else NA_real_,
      weight = component$weight,
      normalized_weight = weights[[index]],
      attainment_probability = probability,
      median_metric = stats::median(metric[, index], na.rm = TRUE),
      expected_utility = mean(utility, na.rm = TRUE),
      constraint_pass = !component$hard_constraint ||
        (is.finite(probability) && probability >= minimum),
      stringsAsFactors = FALSE
    )
    long[[index]] <- data.frame(
      SIM = common, component_id = component$component_id,
      endpoint_id = component$endpoint$id,
      role = component$role, metric = metric[, index],
      attained = as.logical(attained[, index]), score = score[, index],
      utility = utility, stringsAsFactors = FALSE
    )
  }
  utilities <- exp(-pmax(score, 0))
  utilities[!is.finite(utilities)] <- 0
  draw_utility <- drop(utilities %*% weights)
  joint <- apply(attained, 1L, function(value) all(as.logical(value)))
  primary <- which(vapply(
    components, function(component) identical(component$role, "primary"),
    logical(1)
  ))
  hard <- which(vapply(
    components, function(component) isTRUE(component$hard_constraint),
    logical(1)
  ))
  hard_draw <- if (length(hard)) {
    apply(attained[, hard, drop = FALSE], 1L, function(value) {
      all(as.logical(value))
    })
  } else rep(TRUE, length(common))
  component_summary <- do.call(rbind, component_summary)
  per_draw <- data.frame(
    SIM = common, metric = draw_utility, attained = joint,
    score = 1 - draw_utility, utility = draw_utility,
    primary_attained = as.logical(attained[, primary]),
    hard_constraints_attained = hard_draw,
    stringsAsFactors = FALSE
  )
  list(
    endpoint_id = endpoint$id, endpoint_version = endpoint$version,
    results = per_draw,
    attainment_probability = mean(joint, na.rm = TRUE),
    joint_attainment_probability = mean(joint, na.rm = TRUE),
    primary_attainment_probability = mean(
      as.logical(attained[, primary]), na.rm = TRUE
    ),
    hard_constraints_pass = all(component_summary$constraint_pass),
    expected_utility = mean(draw_utility, na.rm = TRUE),
    median_metric = stats::median(draw_utility, na.rm = TRUE),
    median_score = stats::median(1 - draw_utility, na.rm = TRUE),
    components = component_summary,
    component_results = do.call(rbind, long),
    component_evaluations = stats::setNames(evaluations, component_ids),
    covariate_freshness = unname(unlist(lapply(
      evaluations, `[[`, "covariate_freshness"
    ), recursive = FALSE)),
    utility_definition = list(
      transform = "exp(-normalized_loss)",
      aggregation = "weighted_arithmetic_mean",
      normalized_weights = stats::setNames(as.list(weights), component_ids)
    ),
    evaluated_at = .lator_now()
  )
}

#' Evaluate predictions against a therapeutic endpoint
#' @param endpoint Endpoint definition.
#' @param predictions Prediction data frame. Optional `SIM` identifies uncertainty replicates.
#' @param patient Patient timeline, required when an endpoint obtains MIC or an event anchor from it.
#' @param interval Optional two-element evaluation interval.
#' @param value_column Optional explicit prediction column. Regimen simulation
#'   uses `"DV"` when residual observation variability is requested and
#'   `"IPRED"` otherwise, preventing a residualised run from being silently
#'   scored on its non-residual individual prediction.
#' @param freshness_override Optional named list with `actor` and `reason`.
#'   This permits stale endpoint covariate evidence for one evaluation and is
#'   retained in the returned audit record; it never changes the endpoint.
#' @return Per-replicate metrics and an aggregate target-attainment summary.
#' @export
lator_endpoint_evaluate <- function(endpoint, predictions, patient = NULL,
                                    interval = NULL, value_column = NULL,
                                    freshness_override = NULL) {
  endpoint <- lator_endpoint_validate(endpoint)
  if (identical(endpoint$kind, "multi_endpoint")) {
    evaluations <- lapply(endpoint$rules$components, function(component) {
      lator_endpoint_evaluate(
        component$endpoint, predictions, patient = patient,
        interval = interval, value_column = value_column,
        freshness_override = freshness_override
      )
    })
    return(.lator_endpoint_combine_evaluations(endpoint, evaluations))
  }
  predictions <- as.data.frame(predictions)
  columns <- .lator_prediction_columns(predictions, value_column)
  predictions$.lator_time <- as.numeric(predictions[[columns$time]])
  predictions$.lator_value <- as.numeric(predictions[[columns$value]])
  predictions$.lator_sim <- if ("SIM" %in% names(predictions)) predictions$SIM else 1L
  if (!is.null(interval)) {
    interval <- as.numeric(interval)
    if (length(interval) != 2L || any(!is.finite(interval)) || interval[1L] >= interval[2L]) .lator_stop("`interval` is invalid.")
    predictions <- predictions[predictions$.lator_time >= interval[1L] & predictions$.lator_time <= interval[2L], , drop = FALSE]
  }
  if (!nrow(predictions)) .lator_stop("No predictions remain in the endpoint evaluation interval.")
  groups <- split(predictions, predictions$.lator_sim)
  freshness_evidence <- list()
  resolve_endpoint_covariate <- function(name, times) {
    values <- .lator_endpoint_covariate(
      patient, name, times, method = "locf",
      max_age = endpoint$rules$mic_max_age,
      freshness_override = freshness_override
    )
    evidence <- attr(values, "freshness_evidence")
    key <- paste(name, min(times), max(times), sep = "|")
    freshness_evidence[[key]] <<- list(
      covariate = name,
      configured_max_age = endpoint$rules$mic_max_age,
      source_event_ids = unique(evidence$source_event_id[nzchar(evidence$source_event_id)]),
      maximum_source_age = max(evidence$age, na.rm = TRUE),
      override = attr(evidence, "freshness_override") %||% NULL
    )
    values
  }

  evaluate_one <- function(data) {
    time <- data$.lator_time; value <- data$.lator_value
    if (endpoint$kind == "therapeutic_range") {
      metric <- if (identical(endpoint$metric, "trough")) min(value, na.rm = TRUE) else {
        duration <- diff(range(time))
        if (duration > 0) .lator_nca_auc(time, value) / duration else utils::tail(value, 1L)
      }
      lower <- endpoint$rules$lower; upper <- endpoint$rules$upper; target <- endpoint$rules$target
      return(c(metric = metric, attained = metric >= lower && metric <= upper,
               score = abs(metric - target) / (upper - lower)))
    }
    if (endpoint$kind == "trough_range") {
      metric <- min(value, na.rm = TRUE); lower <- endpoint$rules$lower; upper <- endpoint$rules$upper
      return(c(metric = metric, attained = metric >= lower && metric <= upper,
               score = abs(metric - mean(c(lower, upper))) / (upper - lower)))
    }
    if (endpoint$kind == "auc_range") {
      metric <- .lator_nca_auc(time, value) * as.numeric(endpoint$rules$scale %||% 1)
      lower <- endpoint$rules$lower; upper <- endpoint$rules$upper
      return(c(metric = metric, attained = metric >= lower && metric <= upper,
               score = abs(metric - mean(c(lower, upper))) / (upper - lower)))
    }
    if (endpoint$kind == "auc_mic_range") {
      auc <- .lator_nca_auc(time, value)
      mic <- resolve_endpoint_covariate(endpoint$rules$mic_variable, time)
      metric <- .lator_nca_auc(time, value / mic)
      lower <- endpoint$rules$lower; upper <- endpoint$rules$upper
      safety <- endpoint$rules$safety_auc_upper
      attained <- metric >= lower && metric <= upper &&
        (is.null(safety) || auc <= safety)
      penalty <- abs(metric - mean(c(lower, upper))) / (upper - lower)
      if (!is.null(safety) && auc > safety) penalty <- penalty + (auc - safety) / safety
      return(c(metric = metric, attained = attained, score = penalty))
    }
    if (endpoint$kind == "peak_mic_safety") {
      mic <- resolve_endpoint_covariate(endpoint$rules$mic_variable, time)
      efficacy <- if (identical(endpoint$rules$efficacy_metric, "AUC/MIC")) {
        .lator_nca_auc(time, value / mic)
      } else max(value / mic, na.rm = TRUE)
      trough <- min(value, na.rm = TRUE)
      lower <- endpoint$rules$efficacy_lower
      upper <- endpoint$rules$efficacy_upper
      attained <- efficacy >= lower &&
        (is.null(upper) || efficacy <= upper) &&
        trough <= endpoint$rules$trough_upper
      score <- max(0, lower - efficacy) / lower +
        max(0, trough - endpoint$rules$trough_upper) /
          endpoint$rules$trough_upper
      if (!is.null(upper)) score <- score + max(0, efficacy - upper) / upper
      return(c(metric = efficacy, attained = attained, score = score))
    }
    if (endpoint$kind == "fraction_time_above_threshold") {
      if (is.null(patient)) .lator_stop("A patient timeline is required to resolve MIC.")
      mic <- resolve_endpoint_covariate(endpoint$rules$mic_variable, time)
      threshold <- mic * endpoint$rules$threshold_multiplier
      effective <- value * endpoint$rules$free_fraction
      metric <- .lator_time_above(time, effective, threshold)
      target <- endpoint$rules$target_fraction
      return(c(metric = metric, attained = metric >= target, score = max(0, target - metric)))
    }
    if (endpoint$kind == "pre_event_target") {
      if (is.null(patient)) .lator_stop("A patient timeline is required to resolve the procedure anchor.")
      anchors <- .lator_active_events(patient, types = "procedure", name = endpoint$rules$anchor)
      if (!length(anchors)) .lator_stop("The endpoint's procedure anchor is absent from the patient timeline.")
      anchor <- utils::tail(vapply(anchors, `[[`, numeric(1), "time"), 1L)
      targets <- endpoint$rules$targets
      window_values <- vapply(seq_len(nrow(targets)), function(index) {
        inside <- time >= anchor + targets$window_start[index] & time <= anchor + targets$window_end[index]
        if (!any(inside)) return(NA_real_)
        mean(value[inside], na.rm = TRUE)
      }, numeric(1))
      attained <- all(is.finite(window_values) & window_values >= targets$lower & window_values <= targets$upper)
      width <- pmax(targets$upper - targets$lower, .Machine$double.eps)
      score <- mean(abs(window_values - (targets$lower + targets$upper) / 2) / width, na.rm = TRUE)
      return(c(metric = mean(window_values, na.rm = TRUE), attained = attained, score = score))
    }
    if (endpoint$kind == "timed_thresholds") {
      targets <- endpoint$rules$targets
      anchor <- 0
      if (identical(endpoint$rules$anchor, "last_dose") && !is.null(patient)) {
        doses <- .lator_match_therapy_events(patient, "dose", endpoint$drug)
        eligible_doses <- Filter(function(event) event$time <= min(time), doses)
        if (length(eligible_doses)) {
          anchor <- max(vapply(eligible_doses, `[[`, numeric(1), "time"))
        }
      }
      measured <- vapply(seq_len(nrow(targets)), function(index) {
        target_time <- anchor + targets$hours_after_dose[index]
        nearest <- which.min(abs(time - target_time))
        if (!length(nearest) ||
            abs(time[nearest] - target_time) > targets$tolerance[index]) {
          return(NA_real_)
        }
        value[nearest]
      }, numeric(1))
      attained <- all(is.finite(measured) &
                        measured >= targets$lower &
                        measured <= targets$upper)
      width <- pmax(
        ifelse(is.finite(targets$lower), targets$upper - targets$lower,
               abs(targets$upper)),
        .Machine$double.eps
      )
      score <- mean(
        pmax(0, targets$lower - measured, measured - targets$upper) / width,
        na.rm = TRUE
      )
      if (any(!is.finite(measured))) score <- Inf
      return(c(metric = mean(measured, na.rm = TRUE), attained = attained, score = score))
    }
    if (endpoint$kind == "time_in_range") {
      metric <- .lator_time_in_range(
        time, value, endpoint$rules$lower, endpoint$rules$upper
      )
      target <- endpoint$rules$target_fraction
      return(c(
        metric = metric, attained = metric >= target,
        score = max(0, target - metric)
      ))
    }
    .lator_stop("Custom endpoint evaluation requires a registered evaluator and is not executable by default.")
  }
  result <- as.data.frame(do.call(rbind, lapply(groups, evaluate_one)))
  result$SIM <- names(groups); rownames(result) <- NULL
  list(
    endpoint_id = endpoint$id, endpoint_version = endpoint$version,
    results = result, attainment_probability = mean(as.logical(result$attained)),
    median_metric = stats::median(result$metric), median_score = stats::median(result$score),
    covariate_freshness = unname(freshness_evidence),
    evaluated_at = .lator_now()
  )
}
