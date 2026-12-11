// R configuration adapter for stochastic maps and MU designs.
// Internal fragment included inside namespace liberation by pk_engine.cpp.
class RStochasticBayesConfigParser : public StochasticBayesMapConfig {
 public:
  explicit RStochasticBayesConfigParser(const Rcpp::List& config) {
    theta_base_ = Rcpp::as<std::vector<double>>(config["theta"]);
    sigma_base_ = Rcpp::as<std::vector<double>>(config["sigma"]);
    omega_base_ = Rcpp::as<std::vector<double>>(config["omega"]);
    theta_free_ = zero_based(Rcpp::as<std::vector<int>>(config["theta_free"]));
    sigma_free_ = zero_based(Rcpp::as<std::vector<int>>(config["sigma_free"]));
    omega_free_ = zero_based(Rcpp::as<std::vector<int>>(config["omega_free"]));
    omega_full_ = Rcpp::as<bool>(config["omega_full"]);
    omega_rows_ = zero_based(Rcpp::as<std::vector<int>>(config["omega_rows"]));
    omega_cols_ = zero_based(Rcpp::as<std::vector<int>>(config["omega_cols"]));
    n_eta_base_ = Rcpp::as<int>(config["n_eta_base"]);
    start_ = Rcpp::as<std::vector<double>>(config["start"]);
    lower_ = Rcpp::as<std::vector<double>>(config["lower"]);
    upper_ = Rcpp::as<std::vector<double>>(config["upper"]);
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
    if (prior_family.size() != prior_index.size() ||
        prior_mean.size() != prior_index.size() ||
        prior_sd.size() != prior_index.size() ||
        prior_shape.size() != prior_index.size() ||
        prior_rate.size() != prior_index.size()) {
      throw std::invalid_argument("Native BAYES prior mapping is inconsistent.");
    }
    for (std::size_t index = 0; index < prior_index.size(); ++index) {
      priors_.push_back(PopulationPrior{
        prior_index[index], prior_family[index], prior_mean[index],
        prior_sd[index], prior_shape[index], prior_rate[index]
      });
    }
    const std::size_t expected = theta_free_.size() + sigma_free_.size() +
      (omega_full_ && !omega_free_.empty() ? omega_base_.size() :
       omega_free_.size());
    if (start_.size() != expected || lower_.size() != expected ||
        upper_.size() != expected || n_eta_base_ < 0 ||
        omega_rows_.size() != omega_base_.size() ||
        omega_cols_.size() != omega_base_.size()) {
      throw std::invalid_argument("Native BAYES parameter map is inconsistent.");
    }

  }
};
inline StochasticBayesMapConfig stochastic_map_config_from_r(const Rcpp::List& config) {
  return RStochasticBayesConfigParser(config);
}
inline StochasticMuConfig stochastic_mu_from_r(
    const Rcpp::List& config, int subjects, int n_eta) {
  StochasticMuConfig result;
    result.active = config.containsElementNamed("active") &&
      Rcpp::as<bool>(config["active"]);
    if (!result.active) return result;
    result.theta = Rcpp::as<std::vector<int>>(config["theta"]);
    result.links = Rcpp::as<std::vector<std::string>>(config["links"]);
    const Rcpp::List source = config["design_columns"];
    if (result.theta.empty() || result.theta.size() != result.links.size() ||
        source.size() != static_cast<int>(result.theta.size())) {
      throw std::invalid_argument("Native BAYES MU configuration is inconsistent.");
    }
    result.design_columns.reserve(result.theta.size());
    for (std::size_t column = 0; column < result.theta.size(); ++column) {
      if (result.theta[column] < 1) {
        throw std::invalid_argument("A native BAYES MU THETA index is invalid.");
      }
      --result.theta[column];
      if (result.links[column] != "identity" && result.links[column] != "log") {
        throw std::invalid_argument("A native BAYES MU link is invalid.");
      }
      Rcpp::NumericMatrix input = source[static_cast<int>(column)];
      if (input.nrow() != subjects || input.ncol() != n_eta) {
        throw std::invalid_argument("A native BAYES MU design has invalid dimensions.");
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
