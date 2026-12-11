# Native stochastic parameter-map projection. This includes prior and MU
# metadata and intentionally remains distinct from likelihood optimizer maps.

.nm_bayes_cpp_map_config <- function(context, map, mu = NULL) {
  priors <- .nm_cpp_prior_config(context$model)
  list(
    theta = as.numeric(context$model$THETAS$Value),
    sigma = as.numeric(context$model$SIGMAS$Value),
    omega = as.numeric(context$model$OMEGAS$Value),
    theta_free = as.integer(map$theta_free),
    sigma_free = as.integer(map$sigma_free),
    omega_free = as.integer(map$omega_free),
    omega_full = isTRUE(map$omega_full),
    omega_rows = as.integer(context$model$OMEGAS$ROW),
    omega_cols = as.integer(context$model$OMEGAS$COL),
    n_eta_base = as.integer(context$model$n_eta),
    start = as.numeric(map$start), lower = as.numeric(map$lower),
    upper = as.numeric(map$upper),
    prior_index = priors$index, prior_family = priors$family,
    prior_mean = priors$mean, prior_sd = priors$sd,
    prior_shape = priors$shape, prior_rate = priors$rate,
    mu = if (isTRUE(mu$active) && length(mu$theta)) list(
      active = TRUE, theta = as.integer(mu$theta),
      links = unname(mu$links[as.character(mu$theta)]),
      design_columns = unname(mu$design_columns)
    ) else list(active = FALSE)
  )
}
