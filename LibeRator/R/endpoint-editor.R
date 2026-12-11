# Endpoint editor schema and definition conversion; no workspace I/O.
.lator_endpoint_template_field <- function(
    name, label, type = "text", required = TRUE, default = "",
    help = "", options = character(), span = 1L) {
  list(
    name = name, label = label, type = type, required = isTRUE(required),
    default = default, help = help, options = as.character(options),
    span = as.integer(span)
  )
}

.lator_endpoint_template_specs <- function() {
  field <- .lator_endpoint_template_field
  common <- function(source_help = "Citation or institutional protocol used for this definition.") {
    list(
      field("source", "Evidence or policy source", required = TRUE,
            help = source_help, span = 2L),
      field("status", "Governance status", type = "select", default = "draft",
            options = c("draft", "reviewed"),
            help = "Qualified status requires a separately attested governance record."),
      field("version", "Endpoint version", default = "1.0.0")
    )
  }
  c(list(
    "template-aed-range" = c(list(
      field("drug", "Drug or analyte"),
      field("unit", "Concentration unit", default = "mg/L"),
      field("lower", "Lower target", type = "number"),
      field("upper", "Upper target", type = "number")
    ), common()),
    "template-vancomycin-aucmic" = c(list(
      field("drug", "Drug", default = "vancomycin"),
      field("unit", "Display unit", default = "AUC24/MIC"),
      field("lower", "Lower AUC/MIC target", type = "number"),
      field("upper", "Upper AUC/MIC target", type = "number"),
      field("safety_auc_upper", "Optional absolute AUC ceiling",
            type = "number", required = FALSE),
      field("mic_variable", "MIC covariate", default = "MIC"),
      field("mic_max_age", "Maximum MIC age (hours)", type = "number",
            default = 168,
            help = "Older MIC evidence is rejected unless an audited override is supplied.")
    ), common()),
    "template-betalactam-ftmic" = c(list(
      field("drug", "Drug"),
      field("target_fraction", "Required interval fraction", type = "number",
            default = 0.4),
      field("mic_variable", "MIC covariate", default = "MIC"),
      field("mic_max_age", "Maximum MIC age (hours)", type = "number",
            default = 168,
            help = "Older MIC evidence is rejected unless an audited override is supplied."),
      field("threshold_multiplier", "MIC multiplier", type = "number",
            default = 1),
      field("free_fraction", "Unbound fraction", type = "number", default = 1)
    ), common()),
    "template-aminoglycoside" = c(list(
      field("drug", "Drug"),
      field("efficacy_metric", "Efficacy metric", type = "select",
            default = "Cmax/MIC", options = c("Cmax/MIC", "AUC/MIC")),
      field("efficacy_lower", "Minimum efficacy ratio", type = "number"),
      field("efficacy_upper", "Optional maximum efficacy ratio",
            type = "number", required = FALSE),
      field("trough_upper", "Trough safety ceiling", type = "number"),
      field("mic_variable", "MIC covariate", default = "MIC"),
      field("mic_max_age", "Maximum MIC age (hours)", type = "number",
            default = 168,
            help = "Older MIC evidence is rejected unless an audited override is supplied."),
      field("unit", "Display unit", default = "ratio")
    ), common()),
    "template-tacrolimus" = c(list(
      field("drug", "Drug", default = "tacrolimus"),
      field("unit", "Concentration unit", default = "ng/mL"),
      field("lower", "Lower trough target", type = "number"),
      field("upper", "Upper trough target", type = "number")
    ), common()),
    "template-mycophenolate" = c(list(
      field("drug", "Drug or analyte", default = "mycophenolic acid"),
      field("unit", "AUC unit", default = "mg*h/L"),
      field("lower", "Lower AUC target", type = "number"),
      field("upper", "Upper AUC target", type = "number")
    ), common()),
    "template-busulfan" = c(list(
      field("drug", "Drug", default = "busulfan"),
      field("unit", "Cumulative AUC unit", default = "mg*h/L"),
      field("lower", "Lower cumulative AUC", type = "number"),
      field("upper", "Upper cumulative AUC", type = "number"),
      field("doses", "Equivalent dose intervals", type = "number", default = 1)
    ), common()),
    "template-methotrexate" = c(list(
      field("drug", "Drug", default = "methotrexate"),
      field("unit", "Concentration unit", default = "micromol/L"),
      field(
        "targets", "Timed thresholds", type = "textarea",
        default = "24,-Inf,10,1\n48,-Inf,1,1",
        help = "One row per checkpoint: hours after dose, lower, upper, tolerance (hours).",
        span = 2L
      )
    ), common()),
    "template-atg-pre-event" = c(list(
      field("drug", "ATG product", default = "ATG"),
      field("unit", "Concentration or exposure unit"),
      field("anchor", "Procedure-event anchor", default = "transplantation"),
      field(
        "targets", "Target windows", type = "textarea",
        default = "-24,-18,1,3\n-6,0,2,4",
        help = "One row per window: start, end, lower, upper; times are relative to the anchor.",
        span = 2L
      )
    ), common()),
    "template-warfarin" = c(list(
      field("drug", "Intervention", default = "warfarin"),
      field("lower", "Lower INR bound", type = "number", default = 2),
      field("upper", "Upper INR bound", type = "number", default = 3),
      field("target_fraction", "Required time in range", type = "number",
            default = 0.7)
    ), common())
  ))
}

.lator_endpoint_templates_for_gui <- function(drug = NULL,
                                               therapeutic_class = "") {
  templates <- .lator_builtin_endpoints()
  specifications <- .lator_endpoint_template_specs()
  preset <- .lator_endpoint_preset_for_drug(drug, therapeutic_class)
  unname(lapply(templates, function(template) {
    template$fields <- specifications[[template$id]] %||% list()
    template$recommended <- !is.null(preset) &&
      identical(template$id, preset$template_id)
    template$preset_label <- if (isTRUE(template$recommended)) {
      preset$label
    } else ""
    if (isTRUE(template$recommended)) {
      defaults <- c(list(drug = as.character(drug)), preset$values)
      template$fields <- lapply(template$fields, function(field) {
        if (field$name %in% names(defaults)) {
          field$default <- defaults[[field$name]]
        }
        field
      })
    }
    template
  }))
}

.lator_endpoint_template_id <- function(endpoint) {
  endpoint <- lator_endpoint_validate(endpoint)
  known <- names(.lator_endpoint_template_specs())
  explicit <- as.character(endpoint$metadata$template_id %||% "")
  if (length(explicit) == 1L && explicit %in% known) return(explicit)
  switch(endpoint$kind,
    "therapeutic_range" = "template-aed-range",
    "auc_mic_range" = "template-vancomycin-aucmic",
    "fraction_time_above_threshold" = "template-betalactam-ftmic",
    "peak_mic_safety" = "template-aminoglycoside",
    "trough_range" = "template-tacrolimus",
    "timed_thresholds" = "template-methotrexate",
    "pre_event_target" = "template-atg-pre-event",
    "time_in_range" = "template-warfarin",
    "auc_range" = {
      domain <- tolower(as.character(endpoint$metadata$domain %||% ""))
      if (identical(domain, "conditioning") ||
          startsWith(tolower(endpoint$id), "busulfan")) {
        "template-busulfan"
      } else {
        "template-mycophenolate"
      }
    },
    NULL
  )
}

.lator_endpoint_rows_text <- function(values, columns) {
  values <- as.data.frame(values)
  if (!nrow(values) || !all(columns %in% names(values))) return("")
  paste(vapply(seq_len(nrow(values)), function(index) {
    paste(vapply(columns, function(column) {
      as.character(values[[column]][[index]])
    }, character(1)), collapse = ",")
  }, character(1)), collapse = "\n")
}

.lator_endpoint_edit_values <- function(endpoint) {
  endpoint <- lator_endpoint_validate(endpoint)
  template_id <- .lator_endpoint_template_id(endpoint)
  if (is.null(template_id)) return(NULL)
  values <- list(
    drug = endpoint$drug, unit = endpoint$unit, source = endpoint$source,
    status = endpoint$status, version = endpoint$version
  )
  rules <- endpoint$rules
  values <- c(values, switch(template_id,
    "template-aed-range" = list(
      lower = rules$lower, upper = rules$upper
    ),
    "template-vancomycin-aucmic" = list(
      lower = rules$lower, upper = rules$upper,
      mic_variable = rules$mic_variable,
      safety_auc_upper = rules$safety_auc_upper %||% "",
      mic_max_age = rules$mic_max_age
    ),
    "template-betalactam-ftmic" = list(
      target_fraction = rules$target_fraction,
      mic_variable = rules$mic_variable,
      mic_max_age = rules$mic_max_age,
      threshold_multiplier = rules$threshold_multiplier,
      free_fraction = rules$free_fraction
    ),
    "template-aminoglycoside" = list(
      efficacy_metric = rules$efficacy_metric,
      efficacy_lower = rules$efficacy_lower,
      efficacy_upper = rules$efficacy_upper %||% "",
      trough_upper = rules$trough_upper,
      mic_variable = rules$mic_variable,
      mic_max_age = rules$mic_max_age
    ),
    "template-tacrolimus" = list(
      lower = rules$lower, upper = rules$upper
    ),
    "template-mycophenolate" = list(
      lower = rules$lower, upper = rules$upper
    ),
    "template-busulfan" = list(
      lower = rules$lower, upper = rules$upper,
      doses = endpoint$metadata$equivalent_intervals %||%
        rules$scale %||% 1
    ),
    "template-methotrexate" = list(
      targets = .lator_endpoint_rows_text(
        rules$targets,
        c("hours_after_dose", "lower", "upper", "tolerance")
      )
    ),
    "template-atg-pre-event" = list(
      anchor = rules$anchor,
      targets = .lator_endpoint_rows_text(
        rules$targets,
        c("window_start", "window_end", "lower", "upper")
      )
    ),
    "template-warfarin" = list(
      lower = rules$lower, upper = rules$upper,
      target_fraction = rules$target_fraction
    )
  ))
  list(template_id = template_id, values = values)
}

.lator_next_endpoint_version <- function(endpoint, endpoints = list()) {
  endpoint <- lator_endpoint_validate(endpoint)
  used <- vapply(endpoints, function(candidate) {
    paste(candidate$id, candidate$version, sep = "@")
  }, character(1))
  parts <- regmatches(
    endpoint$version,
    regexec("^([0-9]+)\\.([0-9]+)\\.([0-9]+)$", endpoint$version)
  )[[1L]]
  if (length(parts) == 4L) {
    prefix <- paste(parts[[2L]], parts[[3L]], sep = ".")
    patch <- as.integer(parts[[4L]]) + 1L
    repeat {
      candidate <- paste(prefix, patch, sep = ".")
      if (!paste(endpoint$id, candidate, sep = "@") %in% used) {
        return(candidate)
      }
      patch <- patch + 1L
    }
  }
  suffix <- 1L
  repeat {
    candidate <- paste(endpoint$version, suffix, sep = ".")
    if (!paste(endpoint$id, candidate, sep = "@") %in% used) {
      return(candidate)
    }
    suffix <- suffix + 1L
  }
}

.lator_endpoint_edit_payload <- function(endpoint, endpoints = list(),
                                         original_key = "") {
  values <- .lator_endpoint_edit_values(endpoint)
  if (is.null(values)) return(NULL)
  values$values$version <- .lator_next_endpoint_version(endpoint, endpoints)
  list(
    original_key = original_key,
    original_version = endpoint$version,
    template_id = values$template_id,
    values = values$values
  )
}

.lator_endpoint_template_text <- function(values, name, default = "",
                                          required = TRUE) {
  value <- values[[name]] %||% default
  if (length(value) != 1L || is.na(value)) {
    .lator_stop("Endpoint field `", name, "` must contain one value.")
  }
  value <- trimws(as.character(value))
  if (isTRUE(required) && !nzchar(value)) {
    .lator_stop("Endpoint field `", name, "` is required.")
  }
  value
}

.lator_endpoint_template_number <- function(
    values, name, default = NULL, required = TRUE) {
  value <- values[[name]] %||% default
  if (is.null(value) || !length(value) ||
      (length(value) == 1L && !nzchar(trimws(as.character(value))))) {
    if (isTRUE(required)) {
      .lator_stop("Endpoint field `", name, "` is required.")
    }
    return(NULL)
  }
  .lator_number(value, paste0("endpoint field ", name))
}

.lator_endpoint_template_targets <- function(value, columns, label) {
  if (is.data.frame(value)) {
    if (!all(columns %in% names(value)) || !nrow(value)) {
      .lator_stop(label, " requires columns: ", paste(columns, collapse = ", "), ".")
    }
    return(value[columns])
  }
  text <- trimws(as.character(value %||% ""))
  if (length(text) != 1L || !nzchar(text)) {
    .lator_stop(label, " requires at least one target row.")
  }
  lines <- trimws(unlist(strsplit(gsub(";", "\n", text, fixed = TRUE), "\r?\n")))
  lines <- lines[nzchar(lines)]
  rows <- lapply(lines, function(line) {
    trimws(strsplit(line, ",", fixed = TRUE)[[1L]])
  })
  if (!length(rows) || any(lengths(rows) != length(columns))) {
    .lator_stop(
      label, " rows must contain ", length(columns),
      " comma-separated values: ", paste(columns, collapse = ", "), "."
    )
  }
  matrix <- do.call(rbind, rows)
  output <- as.data.frame(
    lapply(seq_along(columns), function(index) {
      suppressWarnings(as.numeric(matrix[, index]))
    }),
    stringsAsFactors = FALSE
  )
  names(output) <- columns
  if (any(is.na(as.matrix(output)))) {
    .lator_stop(label, " contains a non-numeric or missing value.")
  }
  output
}

.lator_endpoint_from_template <- function(template_id, values = list()) {
  template_id <- .lator_scalar(template_id, "template_id")
  if (!template_id %in% names(.lator_endpoint_template_specs())) {
    .lator_stop("Unknown therapeutic endpoint template: ", template_id)
  }
  if (!is.list(values)) .lator_stop("Endpoint template values must be a list.")
  text <- function(name, default = "", required = TRUE) {
    .lator_endpoint_template_text(values, name, default, required)
  }
  number <- function(name, default = NULL, required = TRUE) {
    .lator_endpoint_template_number(values, name, default, required)
  }
  source <- text("source")
  status <- match.arg(text("status", "draft"), c("draft", "reviewed", "qualified"))
  version <- text("version", "1.0.0")
  endpoint <- switch(template_id,
    "template-aed-range" = lator_endpoint_aed(
      text("drug"), number("lower"), number("upper"), text("unit"),
      source, status = status
    ),
    "template-vancomycin-aucmic" = lator_endpoint_vancomycin(
      drug = text("drug", "vancomycin"),
      lower = number("lower"), upper = number("upper"), source = source,
      mic_variable = text("mic_variable", "MIC"),
      mic_max_age = number("mic_max_age", 168),
      safety_auc_upper = number("safety_auc_upper", required = FALSE),
      unit = text("unit", "AUC24/MIC"), status = status
    ),
    "template-betalactam-ftmic" = lator_endpoint_beta_lactam(
      drug = text("drug"),
      target_fraction = number("target_fraction", 0.4),
      mic_variable = text("mic_variable", "MIC"),
      mic_max_age = number("mic_max_age", 168),
      threshold_multiplier = number("threshold_multiplier", 1),
      free_fraction = number("free_fraction", 1),
      source = source, status = status
    ),
    "template-aminoglycoside" = lator_endpoint_aminoglycoside(
      drug = text("drug"),
      efficacy_lower = number("efficacy_lower"),
      trough_upper = number("trough_upper"), source = source,
      efficacy_upper = number("efficacy_upper", required = FALSE),
      efficacy_metric = text("efficacy_metric", "Cmax/MIC"),
      mic_variable = text("mic_variable", "MIC"),
      mic_max_age = number("mic_max_age", 168),
      unit = text("unit", "ratio"), status = status
    ),
    "template-tacrolimus" = lator_endpoint_tacrolimus(
      lower = number("lower"), upper = number("upper"), unit = text("unit"),
      source = source, drug = text("drug", "tacrolimus"), status = status
    ),
    "template-mycophenolate" = lator_endpoint_mycophenolate(
      lower = number("lower"), upper = number("upper"), unit = text("unit"),
      source = source, drug = text("drug", "mycophenolic acid"),
      status = status
    ),
    "template-busulfan" = lator_endpoint_busulfan(
      lower = number("lower"), upper = number("upper"), unit = text("unit"),
      source = source, doses = number("doses", 1),
      drug = text("drug", "busulfan"), status = status
    ),
    "template-methotrexate" = lator_endpoint_methotrexate(
      targets = .lator_endpoint_template_targets(
        values$targets,
        c("hours_after_dose", "lower", "upper", "tolerance"),
        "Methotrexate timed thresholds"
      ),
      unit = text("unit"), source = source,
      drug = text("drug", "methotrexate"), status = status
    ),
    "template-atg-pre-event" = lator_endpoint_atg(
      drug = text("drug", "ATG"),
      targets = .lator_endpoint_template_targets(
        values$targets,
        c("window_start", "window_end", "lower", "upper"),
        "ATG target windows"
      ),
      unit = text("unit"), source = source,
      anchor = text("anchor", "transplantation"), status = status
    ),
    "template-warfarin" = lator_endpoint_warfarin(
      lower = number("lower", 2), upper = number("upper", 3),
      target_fraction = number("target_fraction", 0.7), source = source,
      drug = text("drug", "warfarin"), status = status
    )
  )
  endpoint$version <- .lator_scalar(version, "version", max_chars = 32L)
  endpoint$metadata$template_id <- template_id
  lator_endpoint_validate(endpoint)
}
