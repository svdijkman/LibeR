# Template command conversion reuses LibeRation's public model constructors.
.lator_model_from_template_event <- function(event) {
  template_type <- match.arg(
    as.character(event$template_type %||% "advan"),
    c("advan", "structural")
  )
  name <- .lator_scalar(
    event$name %||% "Patient population model", "name", max_chars = 256L
  )
  if (identical(template_type, "advan")) {
    advan <- as.integer(.lator_number(event$advan %||% 2L, "advan"))
    if (!advan %in% 1:14) .lator_stop("`advan` must be from 1 through 14.")
    ode_advan <- c(6L, 8L, 9L, 13L, 14L)
    trans <- if (advan %in% ode_advan) NULL else {
      value <- as.integer(.lator_number(event$trans %||% 2L, "trans"))
      if (!value %in% 1:6) .lator_stop("`trans` must be from 1 through 6.")
      value
    }
    n_state <- if (advan %in% ode_advan) {
      value <- as.integer(.lator_number(event$n_state %||% 2L, "n_state"))
      if (value < 1L || value > 20L) {
        .lator_stop("ODE templates support between 1 and 20 states.")
      }
      value
    } else NULL
    return(LibeRation::nm_advan_template(
      advan = advan, trans = trans, n_state = n_state, problem = name
    ))
  }
  template <- .lator_scalar(event$template_id, "template_id")
  if (!template %in% LibeRation::nm_structural_templates()$template) {
    .lator_stop("Unknown LibeRation template: ", template)
  }
  model <- LibeRation::nm_model_template(
    template = template,
    iiv = isTRUE(event$iiv),
    residual = as.character(event$residual %||% "proportional"),
    n_transit = as.integer(event$n_transit %||% 3L)
  )
  attr(model, "name") <- name
  model
}
