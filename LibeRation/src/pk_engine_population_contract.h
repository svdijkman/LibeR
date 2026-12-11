// Native population parameter, prior, MU and validated-control contracts.
// Internal fragment included inside namespace liberation by pk_engine.cpp.

struct PopulationParameters {
  std::vector<double> theta;
  std::vector<double> sigma;
  std::vector<double> omega;
  Matrix transform;
};

struct PopulationPrior {
  int native_index = -1;
  std::string family;
  double mean = 0.0;
  double sd = 1.0;
  double shape = std::numeric_limits<double>::quiet_NaN();
  double rate = std::numeric_limits<double>::quiet_NaN();
};

struct PopulationMuConfig {
  bool active = false;
  std::vector<int> theta;
  std::vector<std::string> links;
  std::vector<Matrix> design_columns;

  PopulationMuConfig() = default;



  Vector beta(const PopulationParameters& parameters) const {
    Vector result(static_cast<Eigen::Index>(theta.size()));
    for (std::size_t column = 0; column < theta.size(); ++column) {
      const double value = parameters.theta[static_cast<std::size_t>(theta[column])];
      if (links[column] == "log" && !(value > 0.0)) {
        throw std::domain_error("A log-linked MU THETA is not positive.");
      }
      result[static_cast<Eigen::Index>(column)] =
        links[column] == "log" ? std::log(value) : value;
    }
    return result;
  }

  void recenter(Matrix& eta, const Vector& previous, const Vector& current) const {
    for (std::size_t column = 0; column < design_columns.size(); ++column) {
      eta += design_columns[column] *
        (previous[static_cast<Eigen::Index>(column)] -
         current[static_cast<Eigen::Index>(column)]);
    }
  }
};

// Validated population parameter/control state, independent of R objects.
// Construction is restricted to the boundary parser; estimators consume it.
class RPopulationConfigParser;
class PopulationObjectiveConfig {
 protected:
  PopulationObjectiveConfig() = default;
  friend class RPopulationConfigParser;
  std::string approximation_;
  std::vector<double> theta_base_, sigma_base_, omega_base_, start_;
  std::vector<int> theta_free_, sigma_free_, omega_free_;
  std::vector<int> omega_rows_, omega_cols_;
  bool omega_full_ = false;
  bool use_ode_ = false;
  bool fo_population_batch_requested_ = true;
  bool fo_population_scalar_ = false;
  bool fo_low_rank_ = false;
  double fo_low_rank_tolerance_ = 1e-9;
  double fo_low_rank_condition_tolerance_ = 1e-12;
  double fo_population_max_operations_ = 2e6;
  int n_eta_ = 0;
  int n_eta_base_ = 0;
  int eta_maxit_ = 100;
  double tolerance_ = 1e-7;
  double guard_radius_ = 0.5;
  std::vector<PopulationPrior> priors_;

  static std::vector<int> zero_based(std::vector<int> source) {
    for (int& value : source) {
      if (value < 1) throw std::invalid_argument("A parameter index is invalid.");
      --value;
    }
    return source;
  }
};
