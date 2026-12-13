# Built-in endpoint definitions and documented drug-specific presets.
.lator_builtin_endpoints <- function() list(
  list(id = "template-aed-range", name = "Antiseizure-medicine concentration", kind = "therapeutic_range",
       constructor = "lator_endpoint_aed",
       description = "Individual or reference concentration range with explicit clinical provenance."),
  list(id = "template-vancomycin-aucmic", name = "Vancomycin AUC24/MIC", kind = "auc_mic_range",
       constructor = "lator_endpoint_vancomycin",
       description = "Exposure/MIC efficacy range with an optional absolute AUC safety ceiling."),
  list(id = "template-betalactam-ftmic", name = "Beta-lactam fT>MIC", kind = "fraction_time_above_threshold",
       constructor = "lator_endpoint_beta_lactam",
       description = "Unbound fraction of the interval above an institution-defined MIC multiple."),
  list(id = "template-aminoglycoside", name = "Aminoglycoside efficacy and trough safety", kind = "peak_mic_safety",
       constructor = "lator_endpoint_aminoglycoside",
       description = "Cmax/MIC or AUC/MIC efficacy combined with a trough safety ceiling."),
  list(id = "template-tacrolimus", name = "Tacrolimus predose concentration", kind = "trough_range",
       constructor = "lator_endpoint_tacrolimus",
       description = "Organ-, risk-, and time-after-transplant-specific predose target."),
  list(id = "template-mycophenolate", name = "Mycophenolic-acid AUC", kind = "auc_range",
       constructor = "lator_endpoint_mycophenolate",
       description = "AUC over a configured dosing interval, including limited-sampling workflows."),
  list(id = "template-busulfan", name = "Busulfan cumulative AUC", kind = "auc_range",
       constructor = "lator_endpoint_busulfan",
       description = "Per-dose or cumulative conditioning exposure target."),
  list(id = "template-methotrexate", name = "High-dose methotrexate timed clearance", kind = "timed_thresholds",
       constructor = "lator_endpoint_methotrexate",
       description = "Protocol-specific concentrations at timed post-dose checkpoints."),
  list(id = "template-atg-pre-event", name = "Active ATG transplant exposure", kind = "pre_event_target",
       constructor = "lator_endpoint_atg",
       description = "Concentration or exposure windows relative to transplantation."),
  list(id = "template-warfarin", name = "Warfarin INR time in range", kind = "time_in_range",
       constructor = "lator_endpoint_warfarin",
       description = "Probability and duration of a predicted INR response within its target range.")
)

.lator_endpoint_presets <- function() {
  asm_source <- paste(
    "Reference starting range from Reimers et al. (2018),",
    "Drug Design, Development and Therapy 12:271-280,",
    "doi:10.2147/DDDT.S154388. Drug-fasting steady-state serum range;",
    "confirm the individual target, assay and institutional policy."
  )
  list(
    list(
      id = "preset-carbamazepine", aliases = c("carbamazepine"),
      therapeutic_class = "antiseizure",
      template_id = "template-aed-range",
      label = "Carbamazepine reference serum range",
      values = list(lower = 4, upper = 11, unit = "mg/L", source = asm_source)
    ),
    list(
      id = "preset-lamotrigine", aliases = c("lamotrigine"),
      therapeutic_class = "antiseizure",
      template_id = "template-aed-range",
      label = "Lamotrigine reference serum range",
      values = list(lower = 3, upper = 13, unit = "mg/L", source = asm_source)
    ),
    list(
      id = "preset-levetiracetam", aliases = c("levetiracetam"),
      therapeutic_class = "antiseizure",
      template_id = "template-aed-range",
      label = "Levetiracetam reference serum range",
      values = list(lower = 5, upper = 41, unit = "mg/L", source = asm_source)
    ),
    list(
      id = "preset-phenobarbital",
      aliases = c("phenobarbital", "phenobarbitone"),
      therapeutic_class = "antiseizure",
      template_id = "template-aed-range",
      label = "Phenobarbital reference serum range",
      values = list(lower = 12, upper = 30, unit = "mg/L", source = asm_source)
    ),
    list(
      id = "preset-phenytoin", aliases = c("phenytoin"),
      therapeutic_class = "antiseizure",
      template_id = "template-aed-range",
      label = "Total phenytoin reference serum range",
      values = list(lower = 10, upper = 20, unit = "mg/L", source = asm_source)
    ),
    list(
      id = "preset-valproate",
      aliases = c("valproate", "valproic acid", "sodium valproate"),
      therapeutic_class = "antiseizure",
      template_id = "template-aed-range",
      label = "Valproate reference serum range",
      values = list(lower = 43, upper = 101, unit = "mg/L", source = asm_source)
    ),
    list(
      id = "preset-warfarin-af", aliases = c("warfarin"),
      therapeutic_class = "vitamin-k-antagonist",
      template_id = "template-warfarin",
      label = "Warfarin atrial-fibrillation reference target",
      values = list(
        lower = 2, upper = 3, target_fraction = 0.65,
        source = paste(
          "Editable reference starting point: target INR 2.0-3.0 and",
          "TTR review threshold 65% from NICE NG196 sections 1.6.10-1.6.11;",
          "confirm indication-specific institutional policy."
        )
      )
    ),
    list(
      id = "preset-vancomycin-mrsa", aliases = c("vancomycin"),
      therapeutic_class = "glycopeptide",
      template_id = "template-vancomycin-aucmic",
      label = "Vancomycin serious-MRSA reference target",
      values = list(
        lower = 400, upper = 600, mic_variable = "MIC",
        unit = "AUC24/MIC",
        source = paste(
          "Editable reference starting point from the 2020",
          "ASHP/PIDS/SIDP/IDSA vancomycin consensus guideline",
          "(doi:10.1093/ajhp/zxaa036); serious MRSA infections, assumed",
          "broth-microdilution MIC 1 mg/L. Do not extrapolate without review."
        )
      )
    )
  )
}

.lator_endpoint_preset_for_drug <- function(drug, therapeutic_class = "") {
  if (is.null(drug) || !length(drug) || is.na(drug[[1L]]) ||
      !nzchar(trimws(as.character(drug[[1L]])))) return(NULL)
  normalized <- tolower(trimws(as.character(drug[[1L]])))
  presets <- .lator_endpoint_presets()
  matched <- Filter(function(preset) {
    normalized %in% tolower(preset$aliases)
  }, presets)
  if (!length(matched) && nzchar(trimws(as.character(therapeutic_class %||% "")))) {
    class_name <- tolower(trimws(as.character(therapeutic_class)))
    matched <- Filter(function(preset) {
      identical(tolower(preset$therapeutic_class), class_name)
    }, presets)
    # A class match can identify the endpoint family, but it must never borrow
    # exact drug-specific targets. Those are only prefilled for an exact drug
    # alias match.
    templates <- unique(vapply(matched, `[[`, character(1), "template_id"))
    if (length(templates) == 1L) {
      matched <- list(list(
        id = paste0("class-", class_name),
        aliases = normalized, therapeutic_class = class_name,
        template_id = templates[[1L]],
        label = paste("Suggested", class_name, "endpoint family"),
        values = list()
      ))
    } else {
      matched <- list()
    }
  }
  if (length(matched)) matched[[1L]] else NULL
}
