// R adapter implementation fragment included inside namespace liberation by
// pk_engine.cpp after native services. No include guard/namespace by design.
// diagnostics input conversion, validation and result projection. Exported wrappers
// stay thin and stable; numerical kernels retain their existing operation order.

Rcpp::List r_api_liberation_waic_components(const Rcpp::NumericMatrix& loglik) {
  if (loglik.nrow() < 2 || loglik.ncol() < 1) {
    Rcpp::stop("WAIC requires at least two draws and one pointwise unit.");
  }
  Rcpp::NumericVector lppd(loglik.ncol()), variance(loglik.ncol()),
    elpd(loglik.ncol()), waic(loglik.ncol());
  for (int unit = 0; unit < loglik.ncol(); ++unit) {
    double maximum = -std::numeric_limits<double>::infinity();
    double mean = 0.0;
    for (int draw = 0; draw < loglik.nrow(); ++draw) {
      const double value = loglik(draw, unit);
      if (!std::isfinite(value)) Rcpp::stop("WAIC log likelihood must be finite.");
      maximum = std::max(maximum, value);
      mean += value;
    }
    mean /= loglik.nrow();
    double exponential = 0.0;
    double square = 0.0;
    for (int draw = 0; draw < loglik.nrow(); ++draw) {
      exponential += std::exp(loglik(draw, unit) - maximum);
      const double centered = loglik(draw, unit) - mean;
      square += centered * centered;
    }
    lppd[unit] = maximum + std::log(exponential / loglik.nrow());
    variance[unit] = square / (loglik.nrow() - 1.0);
    elpd[unit] = lppd[unit] - variance[unit];
    waic[unit] = -2.0 * elpd[unit];
  }
  return Rcpp::List::create(
    Rcpp::Named("lppd") = lppd, Rcpp::Named("p_waic") = variance,
    Rcpp::Named("elpd") = elpd, Rcpp::Named("waic") = waic);
}

Rcpp::NumericVector r_api_liberation_ar1_standardize(
    const Rcpp::LogicalVector& observed,
    const Rcpp::IntegerVector& groups, double rho, bool use_ar1) {
  if (groups.size() != observed.size()) {
    Rcpp::stop("Residual group and observation vectors must have equal length.");
  }
  int maximum_group = 0;
  for (int group : groups) {
    if (group != NA_INTEGER) maximum_group = std::max(maximum_group, group);
  }
  Rcpp::NumericVector standardized(observed.size());
  const double innovation_scale = std::sqrt(std::max(0.0, 1.0 - rho * rho));
  for (int group = 1; group <= maximum_group; ++group) {
    bool first = true;
    double previous = 0.0;
    for (R_xlen_t row = 0; row < observed.size(); ++row) {
      if (observed[row] != TRUE || groups[row] != group) continue;
      const double innovation = R::rnorm(0.0, 1.0);
      const double current = use_ar1 && !first ?
        rho * previous + innovation_scale * innovation : innovation;
      standardized[row] = current;
      previous = current;
      first = false;
    }
  }
  return standardized;
}

Rcpp::NumericMatrix r_api_liberation_mixture_component_nll(
    SEXP engine_pointer, const Rcpp::DataFrame& data,
    const Rcpp::NumericVector& theta, const Rcpp::NumericMatrix& eta,
    const Rcpp::NumericVector& sigma) {
  liberation::require_materialized_addl(data);
  Rcpp::XPtr<liberation::ModelEngine> engine(engine_pointer);
  if (engine->mixture_probabilities.empty()) {
    Rcpp::stop("The model does not define a finite mixture.");
  }
  Rcpp::IntegerVector subject_index = data[".ID_INDEX"];
  int n_subjects = 0;
  for (int value : subject_index) n_subjects = std::max(n_subjects, value);
  std::vector<double> theta_values = Rcpp::as<std::vector<double>>(theta);
  std::vector<double> eta_values;
  eta_values.reserve(static_cast<std::size_t>(eta.size()));
  for (int row = 0; row < eta.nrow(); ++row) {
    for (int column = 0; column < eta.ncol(); ++column) eta_values.push_back(eta(row, column));
  }
  std::vector<double> sigma_values = Rcpp::as<std::vector<double>>(sigma);
  Rcpp::NumericMatrix result(n_subjects, engine->mixture_probabilities.size());
  for (std::size_t component = 0; component < engine->mixture_probabilities.size(); ++component) {
    std::vector<int> assignment(static_cast<std::size_t>(n_subjects),
                                static_cast<int>(component + 1));
    std::vector<double> prediction = liberation::simulate_analytical_t(
      *engine, data, theta_values, eta_values, sigma_values, assignment);
    std::vector<double> nll = liberation::residual_subject_nll_t(
      *engine, data, prediction, theta_values, eta_values, sigma_values,
      assignment);
    for (int subject = 0; subject < n_subjects; ++subject) {
      result(subject, static_cast<int>(component)) = nll[static_cast<std::size_t>(subject)];
    }
  }
  return result;
}
