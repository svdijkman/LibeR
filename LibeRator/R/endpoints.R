.lator_endpoint_kinds <- c(
  "therapeutic_range", "pre_event_target", "fraction_time_above_threshold",
  "auc_range", "trough_range", "auc_mic_range", "peak_mic_safety",
  "timed_thresholds", "time_in_range", "multi_endpoint", "custom"
)

.lator_endpoint_component_roles <- c("primary", "secondary", "safety")

.lator_endpoint_qualification_check <- function(status, metadata) {
  if (!identical(status, "qualified")) return(invisible(TRUE))
  attestation <- metadata$qualification_attestation %||% list()
  required <- c("issuer", "reviewer", "reviewed_at", "evidence", "scope")
  missing <- required[!vapply(required, function(field) {
    value <- attestation[[field]] %||% ""
    length(value) == 1L && nzchar(trimws(as.character(value)))
  }, logical(1))]
  reviewed_at <- suppressWarnings(as.POSIXct(
    attestation$reviewed_at %||% NA_character_, tz = "UTC"
  ))
  if (length(missing) || is.na(reviewed_at) ||
      !isTRUE(metadata$research_acknowledged)) {
    .lator_stop(
      "A qualified endpoint requires metadata$qualification_attestation with ",
      "issuer, reviewer, reviewed_at, evidence, and scope, plus ",
      "metadata$research_acknowledged = TRUE. The acknowledgement confirms ",
      "that this LibeRator build remains research-only."
    )
  }
  invisible(TRUE)
}

#' Define a versioned therapeutic endpoint
#'
#' Endpoint definitions are evidence-bearing data, separate from estimation and
#' optimisation code. `draft` endpoints are suitable for exploration; a
#' `qualified` status is an explicit governance assertion by the user, not a
#' certification made by LibeRator.
#'
#' @param id Stable endpoint identifier.
#' @param name Display name.
#' @param drug Drug or intervention name.
#' @param kind Endpoint kind.
#' @param metric Metric evaluated against predicted trajectories.
#' @param unit Endpoint unit.
#' @param rules Named rule list interpreted by the endpoint evaluator.
#' @param source Citation or institutional-policy provenance.
#' @param status `"draft"`, `"reviewed"`, or `"qualified"`.
#' @param version Semantic version string.
#' @param metadata Additional non-executable metadata.
#' @return A serializable `lator_endpoint`.
#' @export
lator_endpoint <- function(id, name, drug, kind, metric, unit = "", rules = list(),
                           source = "", status = c("draft", "reviewed", "qualified"),
                           version = "1.0.0", metadata = list()) {
  status <- match.arg(status)
  if (!is.list(metadata)) .lator_stop("Endpoint metadata must be a list.")
  .lator_endpoint_qualification_check(status, metadata)
  endpoint <- structure(list(
    schema = "liberator.endpoint", schema_version = 1L,
    id = .lator_scalar(id, "id", max_chars = 128L),
    name = .lator_scalar(name, "name", max_chars = 256L),
    drug = .lator_scalar(drug, "drug", max_chars = 128L),
    kind = match.arg(as.character(kind), .lator_endpoint_kinds),
    metric = .lator_scalar(metric, "metric", max_chars = 128L),
    unit = .lator_scalar(unit, "unit", allow_empty = TRUE, max_chars = 64L),
    rules = rules, source = .lator_scalar(source, "source", allow_empty = TRUE, max_chars = 1000L),
    status = status, version = .lator_scalar(version, "version", max_chars = 32L),
    metadata = metadata, created_at = .lator_now()
  ), class = "lator_endpoint")
  lator_endpoint_validate(endpoint)
}

#' Validate an endpoint definition
#' @param endpoint Endpoint object.
#' @return The validated endpoint.
#' @export
lator_endpoint_validate <- function(endpoint) {
  if (is.list(endpoint) && identical(endpoint$schema, "liberator.endpoint") &&
      !inherits(endpoint, "lator_endpoint")) class(endpoint) <- "lator_endpoint"
  if (!inherits(endpoint, "lator_endpoint") || !identical(endpoint$schema, "liberator.endpoint") ||
      as.integer(endpoint$schema_version) != 1L) .lator_stop("Invalid LibeRator endpoint.")
  if (!is.list(endpoint$rules) || !is.list(endpoint$metadata)) .lator_stop("Endpoint rules and metadata must be lists.")
  .lator_endpoint_qualification_check(endpoint$status, endpoint$metadata)
  if (endpoint$kind == "multi_endpoint") {
    components <- endpoint$rules$components
    if (!is.list(components) || length(components) < 2L) {
      .lator_stop("A multi-endpoint objective requires at least two components.")
    }
    components <- lapply(components, function(component) {
      if (!is.list(component) || is.null(component$endpoint)) {
        .lator_stop("Every multi-endpoint component requires an endpoint definition.")
      }
      nested <- lator_endpoint_validate(component$endpoint)
      if (identical(nested$kind, "multi_endpoint")) {
        .lator_stop("Nested multi-endpoint objectives are not supported.")
      }
      role <- match.arg(
        as.character(component$role %||% "secondary"),
        .lator_endpoint_component_roles
      )
      weight <- .lator_number(
        component$weight %||% 1, "component$weight", positive = TRUE
      )
      hard <- isTRUE(component$hard_constraint)
      minimum <- if (hard) {
        .lator_number(
          component$minimum_attainment %||% 0.9,
          "component$minimum_attainment"
        )
      } else NA_real_
      if (hard && (minimum < 0 || minimum > 1)) {
        .lator_stop(
          "Hard-constraint minimum attainment must be between zero and one."
        )
      }
      list(
        component_id = as.character(
          component$component_id %||%
            paste(nested$id, nested$version, sep = "@")
        ),
        endpoint = nested, role = role, weight = weight,
        hard_constraint = hard, minimum_attainment = minimum
      )
    })
    ids <- vapply(components, `[[`, character(1), "component_id")
    if (any(!nzchar(ids)) || anyDuplicated(ids)) {
      .lator_stop("Multi-endpoint component identifiers must be unique.")
    }
    primary <- vapply(
      components, function(component) identical(component$role, "primary"),
      logical(1)
    )
    if (sum(primary) != 1L) {
      .lator_stop("A multi-endpoint objective requires exactly one primary component.")
    }
    drugs <- vapply(
      components, function(component) .lator_drug_key(component$endpoint$drug),
      character(1)
    )
    if (length(unique(drugs)) != 1L ||
        !identical(unique(drugs), .lator_drug_key(endpoint$drug))) {
      .lator_stop(
        "All multi-endpoint components must match the objective's medication."
      )
    }
    endpoint$rules$components <- components
    endpoint$rules$decision_policy <- as.character(
      endpoint$rules$decision_policy %||% "constrained_utility"
    )
    if (!endpoint$rules$decision_policy %in% "constrained_utility") {
      .lator_stop("Unknown multi-endpoint decision policy.")
    }
  }
  if (endpoint$kind %in% c("therapeutic_range", "auc_range", "trough_range")) {
    lower <- .lator_number(endpoint$rules$lower, "rules$lower")
    upper <- .lator_number(endpoint$rules$upper, "rules$upper")
    if (lower >= upper) .lator_stop("Endpoint lower bound must be below its upper bound.")
  }
  if (endpoint$kind == "auc_mic_range") {
    lower <- .lator_number(endpoint$rules$lower, "rules$lower")
    upper <- .lator_number(endpoint$rules$upper, "rules$upper")
    if (lower >= upper) .lator_stop("AUC/MIC lower bound must be below its upper bound.")
    .lator_scalar(endpoint$rules$mic_variable, "rules$mic_variable")
    endpoint$rules$mic_max_age <- .lator_number(
      endpoint$rules$mic_max_age %||% 168, "rules$mic_max_age",
      positive = TRUE
    )
    if (!is.null(endpoint$rules$safety_auc_upper)) {
      .lator_number(endpoint$rules$safety_auc_upper, "rules$safety_auc_upper", positive = TRUE)
    }
  }
  if (endpoint$kind == "peak_mic_safety") {
    .lator_number(endpoint$rules$efficacy_lower, "rules$efficacy_lower", positive = TRUE)
    .lator_number(endpoint$rules$trough_upper, "rules$trough_upper", positive = TRUE)
    if (!is.null(endpoint$rules$efficacy_upper)) {
      upper <- .lator_number(endpoint$rules$efficacy_upper, "rules$efficacy_upper", positive = TRUE)
      if (upper <= endpoint$rules$efficacy_lower) {
        .lator_stop("Peak/MIC upper bound must exceed its lower bound.")
      }
    }
    if (!endpoint$rules$efficacy_metric %in% c("Cmax/MIC", "AUC/MIC")) {
      .lator_stop("Unknown aminoglycoside efficacy metric.")
    }
    endpoint$rules$mic_max_age <- .lator_number(
      endpoint$rules$mic_max_age %||% 168, "rules$mic_max_age",
      positive = TRUE
    )
  }
  if (endpoint$kind == "fraction_time_above_threshold") {
    fraction <- .lator_number(endpoint$rules$target_fraction, "rules$target_fraction")
    if (fraction < 0 || fraction > 1) .lator_stop("Target fraction must be between zero and one.")
    multiplier <- .lator_number(endpoint$rules$threshold_multiplier %||% 1, "rules$threshold_multiplier", positive = TRUE)
    if (!is.null(endpoint$rules$free_fraction)) {
      free <- .lator_number(endpoint$rules$free_fraction, "rules$free_fraction", positive = TRUE)
      if (free > 1) .lator_stop("Free fraction cannot exceed one.")
    }
    endpoint$rules$mic_max_age <- .lator_number(
      endpoint$rules$mic_max_age %||% 168, "rules$mic_max_age",
      positive = TRUE
    )
  }
  if (endpoint$kind == "pre_event_target") {
    targets <- endpoint$rules$targets
    required <- c("window_start", "window_end", "lower", "upper")
    if (!is.data.frame(targets) || !all(required %in% names(targets)) || !nrow(targets)) {
      .lator_stop("Pre-event endpoints require a non-empty target-window data frame.")
    }
    if (any(!is.finite(as.matrix(targets[required]))) || any(targets$window_start > targets$window_end) ||
        any(targets$lower > targets$upper)) .lator_stop("Pre-event target windows are invalid.")
  }
  if (endpoint$kind == "timed_thresholds") {
    targets <- endpoint$rules$targets
    required <- c("hours_after_dose", "lower", "upper", "tolerance")
    if (!is.data.frame(targets) || !nrow(targets) ||
        !all(required %in% names(targets))) {
      .lator_stop("Timed endpoints require hours_after_dose, lower, upper, and tolerance.")
    }
    numeric_targets <- as.matrix(targets[required])
    if (any(is.na(numeric_targets)) ||
        any(targets$lower > targets$upper) ||
        any(targets$tolerance < 0)) {
      .lator_stop("Timed endpoint thresholds are invalid.")
    }
  }
  if (endpoint$kind == "time_in_range") {
    lower <- .lator_number(endpoint$rules$lower, "rules$lower")
    upper <- .lator_number(endpoint$rules$upper, "rules$upper")
    target <- .lator_number(endpoint$rules$target_fraction, "rules$target_fraction")
    if (lower >= upper || target < 0 || target > 1) {
      .lator_stop("Time-in-range rules are invalid.")
    }
  }
  endpoint
}

#' Define one component of a multi-endpoint objective
#'
#' @param endpoint A versioned [lator_endpoint()].
#' @param role `"primary"`, `"secondary"`, or `"safety"`.
#' @param weight Positive utility weight. Weights are normalized within the
#'   endpoint set, so only their relative values matter.
#' @param hard_constraint Whether candidate regimens must satisfy a minimum
#'   target-attainment probability across conditional ETA draws for this component.
#' @param minimum_attainment Required probability when `hard_constraint` is
#'   `TRUE`.
#' @param component_id Optional stable component identifier.
#' @return A serializable endpoint-component specification.
#' @export
lator_endpoint_component <- function(
    endpoint, role = c("primary", "secondary", "safety"), weight = 1,
    hard_constraint = FALSE, minimum_attainment = 0.9,
    component_id = NULL) {
  endpoint <- lator_endpoint_validate(endpoint)
  if (identical(endpoint$kind, "multi_endpoint")) {
    .lator_stop("Nested multi-endpoint objectives are not supported.")
  }
  role <- match.arg(role)
  weight <- .lator_number(weight, "weight", positive = TRUE)
  hard_constraint <- isTRUE(hard_constraint)
  minimum_attainment <- if (hard_constraint) {
    value <- .lator_number(minimum_attainment, "minimum_attainment")
    if (value < 0 || value > 1) {
      .lator_stop("`minimum_attainment` must be between zero and one.")
    }
    value
  } else NA_real_
  list(
    component_id = .lator_scalar(
      component_id %||% paste(endpoint$id, endpoint$version, sep = "@"),
      "component_id", max_chars = 128L
    ),
    endpoint = endpoint, role = role, weight = weight,
    hard_constraint = hard_constraint,
    minimum_attainment = minimum_attainment
  )
}

#' Combine therapeutic endpoints into a versioned clinical objective
#'
#' Candidate regimens are first screened against component-specific
#' conditional-draw chance constraints. Remaining candidates are ranked by expected normalized
#' clinical utility and annotated with joint target attainment and Pareto
#' status. The component weights and thresholds are explicit, versioned
#' clinical inputs rather than hidden application defaults.
#'
#' @param id Stable endpoint-set identifier.
#' @param name Display name.
#' @param drug Medication shared by all components.
#' @param components A list created with [lator_endpoint_component()].
#' @param source Clinical protocol, literature, or governance provenance.
#' @param status `"draft"`, `"reviewed"`, or `"qualified"`.
#' @param version Semantic version string.
#' @param metadata Additional non-executable metadata.
#' @return A versioned `lator_endpoint` with kind `"multi_endpoint"`.
#' @export
lator_endpoint_set <- function(
    id, name, drug, components, source,
    status = c("draft", "reviewed", "qualified"), version = "1.0.0",
    metadata = list()) {
  lator_endpoint(
    id = id, name = name, drug = drug, kind = "multi_endpoint",
    metric = "joint clinical utility", unit = "utility",
    rules = list(
      components = components,
      decision_policy = "constrained_utility"
    ),
    source = source, status = match.arg(status), version = version,
    metadata = c(
      list(
        objective_type = "multi-endpoint",
        utility_transform = "exp(-normalized_loss)"
      ),
      metadata
    )
  )
}

#' @export
print.lator_endpoint <- function(x, ...) {
  cat("LibeRator endpoint:", x$name, "\n")
  cat("  status: RESEARCH ONLY; not a clinical instruction\n")
  cat("  drug:", x$drug, " kind:", x$kind, " status:", x$status, "\n")
  cat("  version:", x$version, " source:", x$source %||% "", "\n")
  if (identical(x$kind, "multi_endpoint")) {
    cat("  components:", length(x$rules$components), "\n")
  }
  invisible(x)
}

#' AED therapeutic-range endpoint
#'
#' The optimisation target is the midpoint of the supplied range. No drug
#' constructor requires an explicit range because targets depend on assay,
#' matrix, indication, population, sampling time, and institutional policy.
#' The GUI may prefill an editable, provenance-labelled drug reference range
#' when one is available.
#' @param drug Drug name.
#' @param lower,upper Therapeutic-range bounds.
#' @param unit Concentration unit.
#' @param source Evidence or policy provenance.
#' @param status Governance status.
#' @param metric Prediction metric; by default average concentration over the
#'   last dose interval.
#' @param metadata Additional metadata, including qualification attestation
#'   when `status = "qualified"`.
#' @export
lator_endpoint_aed <- function(drug, lower, upper, unit, source,
                               status = c("draft", "reviewed", "qualified"),
                               metric = "last_interval_average", metadata = list()) {
  drug <- .lator_scalar(drug, "drug")
  lator_endpoint(
    id = paste0("aed-", tolower(gsub("[^A-Za-z0-9]+", "-", drug))),
    name = paste(drug, "therapeutic range"), drug = drug,
    kind = "therapeutic_range", metric = metric, unit = unit,
    rules = list(lower = lower, upper = upper, target = mean(c(lower, upper))),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "anti-epileptic-drug", target_policy = "range-midpoint"), metadata)
  )
}

#' ATG pre-transplant target endpoint
#' @param drug ATG product/name.
#' @param targets Data frame with `window_start`, `window_end`, `lower`, and
#'   `upper`, expressed relative to the anchor in hours.
#' @param unit Concentration or exposure unit.
#' @param source Evidence or policy provenance.
#' @param anchor Patient procedure-event name used as time zero.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_atg <- function(drug, targets, unit, source, anchor = "transplantation",
                               status = c("draft", "reviewed", "qualified"), metadata = list()) {
  lator_endpoint(
    id = paste0("atg-", tolower(gsub("[^A-Za-z0-9]+", "-", drug))),
    name = paste(drug, "pre-transplant targets"), drug = drug,
    kind = "pre_event_target", metric = "window_concentration", unit = unit,
    rules = list(targets = as.data.frame(targets), anchor = anchor),
    source = source, status = match.arg(status), metadata = c(list(domain = "ATG"), metadata)
  )
}

#' Beta-lactam fraction-of-time-above-MIC endpoint
#' @param drug Drug name.
#' @param target_fraction Required fraction of an interval above threshold.
#' @param mic_variable Covariate/event name containing MIC.
#' @param threshold_multiplier Threshold as a multiple of MIC.
#' @param free_fraction Fraction unbound; use one if predictions are already free concentrations.
#' @param mic_max_age Maximum age in hours of MIC evidence. Stale evidence is
#'   rejected unless an audited evaluation-time override is supplied.
#' @param source Evidence or policy provenance.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_beta_lactam <- function(drug, target_fraction = 0.4,
                                       mic_variable = "MIC", threshold_multiplier = 1,
                                       free_fraction = 1, mic_max_age = 168, source,
                                       status = c("draft", "reviewed", "qualified"),
                                       metadata = list()) {
  lator_endpoint(
    id = paste0("betalactam-", tolower(gsub("[^A-Za-z0-9]+", "-", drug))),
    name = paste(drug, "time above MIC"), drug = drug,
    kind = "fraction_time_above_threshold", metric = "fT>MIC", unit = "fraction",
    rules = list(target_fraction = target_fraction, mic_variable = mic_variable,
                 threshold_multiplier = threshold_multiplier,
                 free_fraction = free_fraction, mic_max_age = mic_max_age),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "beta-lactam"), metadata)
  )
}

#' Vancomycin AUC/MIC endpoint
#'
#' Target values are deliberately supplied by the caller so an institution can
#' bind the definition to its approved indication, MIC method, and protocol.
#' @param drug Drug name.
#' @param lower,upper AUC/MIC target bounds.
#' @param source Guideline or institutional-policy provenance.
#' @param mic_variable Patient covariate containing MIC.
#' @param mic_max_age Maximum age in hours of MIC evidence.
#' @param safety_auc_upper Optional absolute AUC safety ceiling.
#' @param unit Display unit.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_vancomycin <- function(
    drug = "vancomycin", lower, upper, source, mic_variable = "MIC",
    safety_auc_upper = NULL, unit = "AUC24/MIC", mic_max_age = 168,
    status = c("draft", "reviewed", "qualified"), metadata = list()) {
  lator_endpoint(
    id = paste0("vancomycin-aucmic-", tolower(gsub("[^A-Za-z0-9]+", "-", drug))),
    name = paste(drug, "AUC/MIC target"), drug = drug,
    kind = "auc_mic_range", metric = "AUC24/MIC", unit = unit,
    rules = list(
      lower = lower, upper = upper, mic_variable = mic_variable,
      safety_auc_upper = safety_auc_upper, mic_max_age = mic_max_age
    ),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "glycopeptide", target_policy = "efficacy-and-safety"), metadata)
  )
}

#' Aminoglycoside exposure endpoint
#' @param drug Drug name.
#' @param efficacy_lower Required lower Cmax/MIC or AUC/MIC ratio.
#' @param trough_upper Trough safety ceiling.
#' @param source Evidence or policy provenance.
#' @param efficacy_upper Optional upper efficacy-exposure bound.
#' @param efficacy_metric `"Cmax/MIC"` or `"AUC/MIC"`.
#' @param mic_variable Patient covariate containing MIC.
#' @param mic_max_age Maximum age in hours of MIC evidence.
#' @param unit Display unit for the efficacy ratio.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_aminoglycoside <- function(
    drug, efficacy_lower, trough_upper, source, efficacy_upper = NULL,
    efficacy_metric = c("Cmax/MIC", "AUC/MIC"), mic_variable = "MIC",
    unit = "ratio", mic_max_age = 168,
    status = c("draft", "reviewed", "qualified"),
    metadata = list()) {
  efficacy_metric <- match.arg(efficacy_metric)
  lator_endpoint(
    id = paste0("aminoglycoside-", tolower(gsub("[^A-Za-z0-9]+", "-", drug))),
    name = paste(drug, efficacy_metric, "with trough safety"), drug = drug,
    kind = "peak_mic_safety", metric = efficacy_metric, unit = unit,
    rules = list(
      efficacy_lower = efficacy_lower, efficacy_upper = efficacy_upper,
      efficacy_metric = efficacy_metric, trough_upper = trough_upper,
      mic_variable = mic_variable, mic_max_age = mic_max_age
    ),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "aminoglycoside", target_policy = "composite"), metadata)
  )
}

#' Tacrolimus trough endpoint
#' @param lower,upper Predose concentration bounds.
#' @param unit Concentration unit.
#' @param source Evidence or policy provenance.
#' @param drug Drug name.
#' @param status Governance status.
#' @param metadata Organ, time-after-transplant, and risk-stratum metadata.
#' @export
lator_endpoint_tacrolimus <- function(
    lower, upper, unit, source, drug = "tacrolimus",
    status = c("draft", "reviewed", "qualified"), metadata = list()) {
  lator_endpoint(
    id = "tacrolimus-trough", name = "Tacrolimus predose target", drug = drug,
    kind = "trough_range", metric = "C0", unit = unit,
    rules = list(lower = lower, upper = upper),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "transplant-immunosuppression"), metadata)
  )
}

#' Mycophenolic-acid AUC endpoint
#' @param lower,upper AUC bounds over the configured interval.
#' @param unit AUC unit.
#' @param source Evidence or policy provenance.
#' @param drug Drug/analyte name.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_mycophenolate <- function(
    lower, upper, unit, source, drug = "mycophenolic acid",
    status = c("draft", "reviewed", "qualified"), metadata = list()) {
  lator_endpoint(
    id = "mycophenolic-acid-auc", name = "Mycophenolic acid AUC target",
    drug = drug, kind = "auc_range", metric = "AUC0-tau", unit = unit,
    rules = list(lower = lower, upper = upper, scale = 1),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "transplant-immunosuppression"), metadata)
  )
}

#' Busulfan cumulative-AUC endpoint
#' @param lower,upper Cumulative AUC bounds.
#' @param unit AUC unit.
#' @param source Evidence or policy provenance.
#' @param doses Number of equivalent dose intervals represented by the target.
#' @param drug Drug name.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_busulfan <- function(
    lower, upper, unit, source, doses = 1L, drug = "busulfan",
    status = c("draft", "reviewed", "qualified"), metadata = list()) {
  doses <- .lator_number(doses, "doses", positive = TRUE)
  lator_endpoint(
    id = "busulfan-cumulative-auc", name = "Busulfan cumulative AUC target",
    drug = drug, kind = "auc_range", metric = "cumulative AUC", unit = unit,
    rules = list(lower = lower, upper = upper, scale = doses),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "conditioning", equivalent_intervals = doses), metadata)
  )
}

#' High-dose methotrexate timed-concentration endpoint
#' @param targets Data frame with `hours_after_dose`, `upper`, and optional
#'   `lower` and `tolerance` columns.
#' @param unit Concentration unit.
#' @param source Evidence or policy provenance.
#' @param drug Drug name.
#' @param default_tolerance Default nearest-prediction tolerance in hours.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_methotrexate <- function(
    targets, unit, source, drug = "methotrexate", default_tolerance = 1,
    status = c("draft", "reviewed", "qualified"), metadata = list()) {
  targets <- as.data.frame(targets)
  if (!"lower" %in% names(targets)) targets$lower <- -Inf
  if (!"tolerance" %in% names(targets)) targets$tolerance <- default_tolerance
  lator_endpoint(
    id = "methotrexate-timed-clearance",
    name = "High-dose methotrexate timed clearance", drug = drug,
    kind = "timed_thresholds", metric = "timed concentration", unit = unit,
    rules = list(targets = targets, anchor = "last_dose"),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "high-dose-methotrexate", target_policy = "timed-safety"), metadata)
  )
}

#' Warfarin INR time-in-range endpoint
#' @param lower,upper INR bounds.
#' @param target_fraction Required fraction of the forecast interval in range.
#' @param source Evidence or institutional-policy provenance.
#' @param drug Intervention name.
#' @param status Governance status.
#' @param metadata Additional metadata.
#' @export
lator_endpoint_warfarin <- function(
    lower, upper, target_fraction, source, drug = "warfarin",
    status = c("draft", "reviewed", "qualified"), metadata = list()) {
  lator_endpoint(
    id = "warfarin-inr-time-in-range", name = "Warfarin INR time in range",
    drug = drug, kind = "time_in_range", metric = "INR TTR", unit = "fraction",
    rules = list(
      lower = lower, upper = upper, target_fraction = target_fraction
    ),
    source = source, status = match.arg(status),
    metadata = c(list(domain = "anticoagulation", prediction_endpoint = "INR"), metadata)
  )
}
