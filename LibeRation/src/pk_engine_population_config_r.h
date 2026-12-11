// R input validation/conversion for population and MU configurations.
// Included inside namespace liberation by pk_engine.cpp.
inline PopulationMuConfig population_mu_from_r(
    const Rcpp::List& config, int subjects, int n_eta) {
  PopulationMuConfig result;
    result.active = config.containsElementNamed("active") &&
      Rcpp::as<bool>(config["active"]);
    if (!result.active) return result;
    result.theta = Rcpp::as<std::vector<int>>(config["theta"]);
    result.links = Rcpp::as<std::vector<std::string>>(config["links"]);
    const Rcpp::List source = config["design_columns"];
    if (result.theta.empty() || result.theta.size() != result.links.size() ||
        source.size() != static_cast<int>(result.theta.size())) {
      throw std::invalid_argument(
        "Compiled population MU configuration is inconsistent.");
    }
    result.design_columns.reserve(result.theta.size());
    for (std::size_t column = 0; column < result.theta.size(); ++column) {
      if (result.theta[column] < 1) {
        throw std::invalid_argument(
          "A compiled population MU THETA index is invalid.");
      }
      --result.theta[column];
      if (result.links[column] != "identity" && result.links[column] != "log") {
        throw std::invalid_argument("A compiled population MU link is invalid.");
      }
      Rcpp::NumericMatrix input = source[static_cast<int>(column)];
      if (input.nrow() != subjects || input.ncol() != n_eta) {
        throw std::invalid_argument(
          "A compiled population MU design has invalid dimensions.");
      }
      Matrix design(subjects, n_eta);
      for (int row = 0; row < subjects; ++row) {
        for (int effect = 0; effect < n_eta; ++effect) {
          design(row, effect) = input(row, effect);
        }
      }
      result.design_columns.push_back(std::move(design));
    }

  return result;
}

class RPopulationConfigParser : public PopulationObjectiveConfig {
 public:
  explicit RPopulationConfigParser(const Rcpp::List& config) {
    approximation_ = Rcpp::as<std::string>(config["approximation"]);
    if (approximation_ != "fo" && approximation_ != "its" &&
        approximation_ != "foce" && approximation_ != "focei" &&
        approximation_ != "laplace") {
      throw std::invalid_argument("Unknown compiled population approximation.");
    }
    theta_base_ = Rcpp::as<std::vector<double>>(config["theta"]);
    sigma_base_ = Rcpp::as<std::vector<double>>(config["sigma"]);
    omega_base_ = Rcpp::as<std::vector<double>>(config["omega"]);
    theta_free_ = zero_based(Rcpp::as<std::vector<int>>(config["theta_free"]));
    sigma_free_ = zero_based(Rcpp::as<std::vector<int>>(config["sigma_free"]));
    omega_free_ = zero_based(Rcpp::as<std::vector<int>>(config["omega_free"]));
    omega_full_ = Rcpp::as<bool>(config["omega_full"]);
    omega_rows_ = zero_based(Rcpp::as<std::vector<int>>(config["omega_rows"]));
    omega_cols_ = zero_based(Rcpp::as<std::vector<int>>(config["omega_cols"]));
    n_eta_ = Rcpp::as<int>(config["n_eta"]);
    n_eta_base_ = Rcpp::as<int>(config["n_eta_base"]);
    eta_maxit_ = Rcpp::as<int>(config["eta_maxit"]);
    tolerance_ = Rcpp::as<double>(config["tolerance"]);
    use_ode_ = Rcpp::as<bool>(config["use_ode"]);
    fo_population_batch_requested_ = Rcpp::as<bool>(config["fo_population_batch"]);
    fo_population_scalar_ =
      config.containsElementNamed("fo_population_scalar") &&
      Rcpp::as<bool>(config["fo_population_scalar"]);
    fo_low_rank_ =
      config.containsElementNamed("fo_low_rank") &&
      Rcpp::as<bool>(config["fo_low_rank"]);
    fo_low_rank_tolerance_ = config.containsElementNamed("fo_low_rank_tolerance") ?
      Rcpp::as<double>(config["fo_low_rank_tolerance"]) : 1e-9;
    fo_low_rank_condition_tolerance_ =
      config.containsElementNamed("fo_low_rank_condition_tolerance") ?
      Rcpp::as<double>(config["fo_low_rank_condition_tolerance"]) : 1e-12;
    fo_population_max_operations_ =
      Rcpp::as<double>(config["fo_population_max_operations"]);
    guard_radius_ = Rcpp::as<double>(config["guard_radius"]);
    start_ = Rcpp::as<std::vector<double>>(config["start"]);
    if (eta_maxit_ < 1 || tolerance_ <= 0.0 || !std::isfinite(tolerance_) ||
        guard_radius_ <= 0.0 || !std::isfinite(guard_radius_) ||
        fo_population_max_operations_ <= 0.0 ||
        !std::isfinite(fo_population_max_operations_) ||
        fo_low_rank_tolerance_ < 0.0 ||
        !std::isfinite(fo_low_rank_tolerance_) ||
        fo_low_rank_condition_tolerance_ <= 0.0 ||
        !std::isfinite(fo_low_rank_condition_tolerance_)) {
      throw std::invalid_argument("Compiled population controls are invalid.");
    }
    if (omega_rows_.size() != omega_base_.size() ||
        omega_cols_.size() != omega_base_.size()) {
      throw std::invalid_argument("Compiled OMEGA mapping is inconsistent.");
    }
    const std::vector<int> prior_index = zero_based(
      Rcpp::as<std::vector<int>>(config["prior_index"]));
    const std::vector<std::string> prior_family =
      Rcpp::as<std::vector<std::string>>(config["prior_family"]);
    const std::vector<double> prior_mean =
      Rcpp::as<std::vector<double>>(config["prior_mean"]);
    const std::vector<double> prior_sd =
      Rcpp::as<std::vector<double>>(config["prior_sd"]);
    const std::vector<double> prior_shape =
      Rcpp::as<std::vector<double>>(config["prior_shape"]);
    const std::vector<double> prior_rate =
      Rcpp::as<std::vector<double>>(config["prior_rate"]);
    const std::size_t prior_count = prior_index.size();
    if (prior_family.size() != prior_count || prior_mean.size() != prior_count ||
        prior_sd.size() != prior_count || prior_shape.size() != prior_count ||
        prior_rate.size() != prior_count) {
      throw std::invalid_argument("Compiled prior mapping is inconsistent.");
    }
    priors_.reserve(prior_count);
    for (std::size_t index = 0; index < prior_count; ++index) {
      priors_.push_back(PopulationPrior{
        prior_index[index], prior_family[index], prior_mean[index],
        prior_sd[index], prior_shape[index], prior_rate[index]
      });
    }

  }
};
inline PopulationObjectiveConfig population_config_from_r(const Rcpp::List& config) {
  return RPopulationConfigParser(config);
}
