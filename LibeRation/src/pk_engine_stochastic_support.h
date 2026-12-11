// Internal implementation fragment included inside namespace liberation by
// pk_engine.cpp. It intentionally has no include guard or namespace declaration.
// Contains shared stochastic parameter maps, MU configuration, subject-parallel support, and the native subject pool.

// Native fixed-ETA SAEM M-step.  This file is included inside namespace
// liberation by pk_engine.cpp so that it can reuse ObjectiveTape without
// exposing implementation-only types in installed headers.

struct SaemPrior {
  int native_index = -1;
  std::string family;
  double mean = 0.0;
  double sd = 1.0;
  double shape = std::numeric_limits<double>::quiet_NaN();
  double rate = std::numeric_limits<double>::quiet_NaN();
};

struct SaemEvaluation {
  double value = 1e100;
  Vector gradient;
  // Gradient in the complete objective-tape domain
  // THETA, ETA, SIGMA, OMEGA.  The optimizer uses the encoded subset above;
  // retaining this vector lets exact sufficient-statistic updates reuse the
  // final Reverse(1) sweep instead of evaluating the full weighted Q again.
  Vector native_gradient;
};

struct StochasticBayesParameters {
  std::vector<double> theta;
  std::vector<double> sigma;
  std::vector<double> omega;
  double log_jacobian = 0.0;
};

// Both R adapters and native proposal consumers enforce the same read contract
// before any point buffer writes. ETA values are visited in column-major order.
inline void validate_stochastic_parameters_native(
    const ConstVectorView<double>& theta, const ConstMatrixView& eta,
    const ConstVectorView<double>& sigma, const ConstVectorView<double>& omega,
    int n_theta, int n_eta, int n_sigma, int n_omega, int subjects) {
  if (theta.size() != static_cast<std::size_t>(n_theta) ||
      eta.nrow() != subjects || eta.ncol() != n_eta ||
      sigma.size() != static_cast<std::size_t>(n_sigma) ||
      omega.size() != static_cast<std::size_t>(n_omega)) {
    throw std::invalid_argument("Persistent stochastic parameter dimensions changed.");
  }
  for (std::size_t index = 0; index < theta.size(); ++index) if (!std::isfinite(theta[index])) {
    throw std::invalid_argument("Persistent stochastic THETAs must be finite.");
  }
  for (int column = 0; column < eta.ncol(); ++column) {
    for (int row = 0; row < eta.nrow(); ++row) if (!std::isfinite(eta(row, column))) {
      throw std::invalid_argument("Persistent stochastic ETAs must be finite.");
    }
  }
  for (std::size_t index = 0; index < sigma.size(); ++index) if (!std::isfinite(sigma[index])) {
    throw std::invalid_argument("Persistent stochastic SIGMAs must be finite.");
  }
  for (std::size_t index = 0; index < omega.size(); ++index) if (!std::isfinite(omega[index])) {
    throw std::invalid_argument("Persistent stochastic OMEGAs must be finite.");
  }
}

class RStochasticBayesConfigParser;
class StochasticBayesMapConfig {
 protected:
  StochasticBayesMapConfig() = default;
  friend class RStochasticBayesConfigParser;
  std::vector<double> theta_base_, sigma_base_, omega_base_;
  std::vector<int> theta_free_, sigma_free_, omega_free_;
  std::vector<int> omega_rows_, omega_cols_;
  std::vector<double> start_, lower_, upper_;
  std::vector<PopulationPrior> priors_;
  bool omega_full_ = false;
  int n_eta_base_ = 0;

  static std::vector<int> zero_based(std::vector<int> source) {
    for (int& value : source) {
      if (value < 1) {
        throw std::invalid_argument("A native BAYES parameter index is invalid.");
      }
      --value;
    }
    return source;
  }
};

// Parameter-map subset needed by the optimized random-walk BAYES sampler.
// This mirrors .nm_outer_map() exactly but intentionally omits derivatives:
// the Metropolis coordinator requires only decoded native values, bounds,
// priors, and the transformation Jacobian.
class StochasticBayesMap : private StochasticBayesMapConfig {
 public:
  explicit StochasticBayesMap(StochasticBayesMapConfig config)
      : StochasticBayesMapConfig(std::move(config)) {}

  std::size_t dimension() const { return start_.size(); }
  const std::vector<double>& start() const { return start_; }
  const std::vector<double>& lower() const { return lower_; }
  const std::vector<double>& upper() const { return upper_; }

  bool in_bounds(const Vector& encoded) const {
    if (static_cast<std::size_t>(encoded.size()) != dimension() ||
        !encoded.allFinite()) return false;
    for (Eigen::Index index = 0; index < encoded.size(); ++index) {
      if (encoded[index] < lower_[static_cast<std::size_t>(index)] ||
          encoded[index] > upper_[static_cast<std::size_t>(index)]) return false;
    }
    return true;
  }

  StochasticBayesParameters decode(const Vector& encoded) const {
    if (!in_bounds(encoded)) {
      throw std::domain_error("Native BAYES proposal is outside its bounds.");
    }
    StochasticBayesParameters result;
    result.theta = theta_base_;
    result.sigma = sigma_base_;
    result.omega = omega_base_;
    std::size_t cursor = 0U;
    for (int index : theta_free_) {
      result.theta[static_cast<std::size_t>(index)] =
        encoded[static_cast<Eigen::Index>(cursor++)];
    }
    for (int index : sigma_free_) {
      const double value = std::exp(
        encoded[static_cast<Eigen::Index>(cursor++)]);
      result.sigma[static_cast<std::size_t>(index)] = value;
      result.log_jacobian += std::log(value);
    }
    if (omega_full_ && !omega_free_.empty()) {
      Matrix lower = Matrix::Zero(n_eta_base_, n_eta_base_);
      for (std::size_t entry = 0; entry < omega_base_.size(); ++entry) {
        const int row = omega_rows_[entry];
        const int column = omega_cols_[entry];
        if (row < 0 || column < 0 || row >= n_eta_base_ || column > row) {
          throw std::invalid_argument("Native BAYES OMEGA coordinates are invalid.");
        }
        const double value = encoded[
          static_cast<Eigen::Index>(cursor + entry)];
        lower(row, column) = row == column ? std::exp(value) : value;
      }
      const Matrix covariance = lower * lower.transpose();
      for (std::size_t entry = 0; entry < omega_base_.size(); ++entry) {
        result.omega[entry] = covariance(
          omega_rows_[entry], omega_cols_[entry]);
      }
      result.log_jacobian += static_cast<double>(n_eta_base_) * std::log(2.0);
      for (int row = 0; row < n_eta_base_; ++row) {
        result.log_jacobian += static_cast<double>(n_eta_base_ + 1 - row) *
          std::log(lower(row, row));
      }
      cursor += omega_base_.size();
    } else {
      for (int index : omega_free_) {
        const double value = std::exp(
          encoded[static_cast<Eigen::Index>(cursor++)]);
        result.omega[static_cast<std::size_t>(index)] = value;
        result.log_jacobian += std::log(value);
      }
    }
    if (cursor != dimension() || !std::isfinite(result.log_jacobian)) {
      throw std::invalid_argument("Native BAYES decoding failed.");
    }
    return result;
  }

  Vector encode(const StochasticBayesParameters& parameters) const {
    Vector encoded(static_cast<Eigen::Index>(dimension()));
    std::size_t cursor = 0U;
    for (int index : theta_free_) {
      encoded[static_cast<Eigen::Index>(cursor++)] =
        parameters.theta[static_cast<std::size_t>(index)];
    }
    for (int index : sigma_free_) {
      const double value = parameters.sigma[static_cast<std::size_t>(index)];
      if (!(value > 0.0)) {
        throw std::domain_error("Native BAYES SIGMA encoding is invalid.");
      }
      encoded[static_cast<Eigen::Index>(cursor++)] = std::log(value);
    }
    if (omega_full_ && !omega_free_.empty()) {
      Matrix covariance = omega_covariance(parameters);
      Eigen::LLT<Matrix> factor(covariance);
      if (factor.info() != Eigen::Success) {
        throw std::domain_error("Native BAYES OMEGA encoding is invalid.");
      }
      const Matrix lower = Matrix(factor.matrixL());
      for (std::size_t entry = 0; entry < omega_base_.size(); ++entry) {
        const int row = omega_rows_[entry];
        const int column = omega_cols_[entry];
        encoded[static_cast<Eigen::Index>(cursor++)] = row == column ?
          std::log(lower(row, column)) : lower(row, column);
      }
    } else {
      for (int index : omega_free_) {
        const double value = parameters.omega[static_cast<std::size_t>(index)];
        if (!(value > 0.0)) {
          throw std::domain_error("Native BAYES OMEGA encoding is invalid.");
        }
        encoded[static_cast<Eigen::Index>(cursor++)] = std::log(value);
      }
    }
    if (cursor != dimension() || !in_bounds(encoded)) {
      throw std::domain_error("Native BAYES encoded state is outside its bounds.");
    }
    return encoded;
  }

  int theta_outer_position(int native_index) const {
    const auto found = std::find(
      theta_free_.begin(), theta_free_.end(), native_index);
    return found == theta_free_.end() ? -1 :
      static_cast<int>(std::distance(theta_free_.begin(), found));
  }

  int omega_outer_position(int native_index) const {
    if (omega_full_) return -1;
    const auto found = std::find(
      omega_free_.begin(), omega_free_.end(), native_index);
    return found == omega_free_.end() ? -1 :
      static_cast<int>(theta_free_.size() + sigma_free_.size() +
        std::distance(omega_free_.begin(), found));
  }

  bool diagonal_omega_inverse_gamma(
      int native_index, double& shape, double& rate) const {
    if (omega_full_ || native_index < 0 ||
        native_index >= static_cast<int>(omega_rows_.size()) ||
        omega_rows_[static_cast<std::size_t>(native_index)] !=
          omega_cols_[static_cast<std::size_t>(native_index)] ||
        omega_outer_position(native_index) < 0) return false;
    const int prior_native = static_cast<int>(theta_base_.size() +
      sigma_base_.size()) + native_index;
    int matches = 0;
    for (const PopulationPrior& prior : priors_) {
      if (prior.native_index == prior_native) {
        if (prior.family != "inverse_gamma" || !(prior.shape > 0.0) ||
            !(prior.rate > 0.0)) return false;
        shape = prior.shape;
        rate = prior.rate;
        ++matches;
      }
    }
    return matches == 1;
  }

  int omega_effect(int native_index) const {
    return native_index >= 0 &&
      native_index < static_cast<int>(omega_rows_.size()) ?
      omega_rows_[static_cast<std::size_t>(native_index)] : -1;
  }

  double log_prior(const StochasticBayesParameters& parameters) const {
    std::vector<double> native;
    native.reserve(parameters.theta.size() + parameters.sigma.size() +
                   parameters.omega.size());
    native.insert(native.end(), parameters.theta.begin(), parameters.theta.end());
    native.insert(native.end(), parameters.sigma.begin(), parameters.sigma.end());
    native.insert(native.end(), parameters.omega.begin(), parameters.omega.end());
    const double log_two_pi = std::log(2.0 * std::acos(-1.0));
    double total = 0.0;
    for (const PopulationPrior& prior : priors_) {
      if (prior.native_index < 0 ||
          prior.native_index >= static_cast<int>(native.size())) {
        return -std::numeric_limits<double>::infinity();
      }
      const double value = native[static_cast<std::size_t>(prior.native_index)];
      double density = -std::numeric_limits<double>::infinity();
      if (prior.family == "normal" || prior.family == "half_normal") {
        if (prior.sd > 0.0 && std::isfinite(value) &&
            (prior.family != "half_normal" || value >= 0.0)) {
          const double z = (value - prior.mean) / prior.sd;
          density = -0.5 * log_two_pi - std::log(prior.sd) - 0.5 * z * z;
          if (prior.family == "half_normal") density += std::log(2.0);
        }
      } else if (prior.family == "lognormal") {
        if (value > 0.0 && prior.sd > 0.0) {
          const double z = (std::log(value) - prior.mean) / prior.sd;
          density = -std::log(value) - 0.5 * log_two_pi -
            std::log(prior.sd) - 0.5 * z * z;
        }
      } else if (prior.family == "inverse_gamma") {
        if (value > 0.0 && prior.shape > 0.0 && prior.rate > 0.0) {
          density = prior.shape * std::log(prior.rate) -
            std::lgamma(prior.shape) -
            (prior.shape + 1.0) * std::log(value) - prior.rate / value;
        }
      } else {
        throw std::invalid_argument("Unknown native BAYES prior family.");
      }
      if (!std::isfinite(density)) {
        return -std::numeric_limits<double>::infinity();
      }
      total += density;
    }
    return total;
  }

  // Return the same -2 log-prior contribution and native-parameter
  // derivative used by PopulationObjective.  Keeping this next to the map
  // makes stochastic marginal objectives independent of R callbacks without
  // changing their prior convention.
  double prior_nll(
      const StochasticBayesParameters& parameters,
      Vector* derivative = nullptr) const {
    std::vector<double> native;
    native.reserve(parameters.theta.size() + parameters.sigma.size() +
                   parameters.omega.size());
    native.insert(native.end(), parameters.theta.begin(), parameters.theta.end());
    native.insert(native.end(), parameters.sigma.begin(), parameters.sigma.end());
    native.insert(native.end(), parameters.omega.begin(), parameters.omega.end());
    if (derivative) {
      derivative->setZero(static_cast<Eigen::Index>(native.size()));
    }
    const double log_two_pi = std::log(2.0 * std::acos(-1.0));
    double log_density = 0.0;
    for (const PopulationPrior& prior : priors_) {
      if (prior.native_index < 0 ||
          prior.native_index >= static_cast<int>(native.size())) {
        throw std::invalid_argument("A native prior refers to an invalid parameter.");
      }
      const double value = native[static_cast<std::size_t>(prior.native_index)];
      double density = -std::numeric_limits<double>::infinity();
      double gradient = std::numeric_limits<double>::quiet_NaN();
      if (prior.family == "normal" || prior.family == "half_normal") {
        if (prior.sd > 0.0 && std::isfinite(value) &&
            (prior.family != "half_normal" || value >= 0.0)) {
          const double z = (value - prior.mean) / prior.sd;
          density = -0.5 * log_two_pi - std::log(prior.sd) - 0.5 * z * z;
          if (prior.family == "half_normal") density += std::log(2.0);
          gradient = 2.0 * (value - prior.mean) / (prior.sd * prior.sd);
        }
      } else if (prior.family == "lognormal") {
        if (value > 0.0 && prior.sd > 0.0) {
          const double z = (std::log(value) - prior.mean) / prior.sd;
          density = -std::log(value) - 0.5 * log_two_pi -
            std::log(prior.sd) - 0.5 * z * z;
          gradient = 2.0 / value + 2.0 * (std::log(value) - prior.mean) /
            (prior.sd * prior.sd * value);
        }
      } else if (prior.family == "inverse_gamma") {
        if (value > 0.0 && prior.shape > 0.0 && prior.rate > 0.0) {
          density = prior.shape * std::log(prior.rate) -
            std::lgamma(prior.shape) -
            (prior.shape + 1.0) * std::log(value) - prior.rate / value;
          gradient = 2.0 * (prior.shape + 1.0) / value -
            2.0 * prior.rate / (value * value);
        }
      } else {
        throw std::invalid_argument("Unknown native prior family.");
      }
      if (!std::isfinite(density) ||
          (derivative && !std::isfinite(gradient))) {
        return 1e100;
      }
      log_density += density;
      if (derivative) (*derivative)[prior.native_index] += gradient;
    }
    return -2.0 * log_density;
  }

  // Map a THETA/SIGMA/OMEGA derivative into the optimizer coordinates.  The
  // full-OMEGA branch differentiates Omega = L L' explicitly, matching
  // .nm_outer_map() rather than approximating the Cholesky chain rule.
  Vector outer_gradient(
      const Vector& encoded, const StochasticBayesParameters& parameters,
      const Vector& native_gradient) const {
    const std::size_t native_size = theta_base_.size() + sigma_base_.size() +
      omega_base_.size();
    if (static_cast<std::size_t>(native_gradient.size()) != native_size ||
        static_cast<std::size_t>(encoded.size()) != dimension()) {
      throw std::invalid_argument("Native stochastic gradient dimensions are inconsistent.");
    }
    Vector result = Vector::Zero(static_cast<Eigen::Index>(dimension()));
    std::size_t cursor = 0U;
    for (int index : theta_free_) {
      result[static_cast<Eigen::Index>(cursor++)] = native_gradient[index];
    }
    const int sigma_offset = static_cast<int>(theta_base_.size());
    for (int index : sigma_free_) {
      result[static_cast<Eigen::Index>(cursor++)] =
        native_gradient[sigma_offset + index] *
        parameters.sigma[static_cast<std::size_t>(index)];
    }
    const int omega_offset = sigma_offset + static_cast<int>(sigma_base_.size());
    if (omega_full_ && !omega_free_.empty()) {
      Matrix lower = Matrix::Zero(n_eta_base_, n_eta_base_);
      for (std::size_t entry = 0; entry < omega_base_.size(); ++entry) {
        const int row = omega_rows_[entry];
        const int column = omega_cols_[entry];
        const double value = encoded[static_cast<Eigen::Index>(cursor + entry)];
        lower(row, column) = row == column ? std::exp(value) : value;
      }
      for (std::size_t encoded_entry = 0; encoded_entry < omega_base_.size();
           ++encoded_entry) {
        Matrix derivative_lower = Matrix::Zero(n_eta_base_, n_eta_base_);
        const int row = omega_rows_[encoded_entry];
        const int column = omega_cols_[encoded_entry];
        derivative_lower(row, column) = row == column ?
          lower(row, column) : 1.0;
        const Matrix derivative = derivative_lower * lower.transpose() +
          lower * derivative_lower.transpose();
        double value = 0.0;
        for (std::size_t native = 0; native < omega_base_.size(); ++native) {
          value += native_gradient[omega_offset + static_cast<int>(native)] *
            derivative(omega_rows_[native], omega_cols_[native]);
        }
        result[static_cast<Eigen::Index>(cursor + encoded_entry)] = value;
      }
      cursor += omega_base_.size();
    } else {
      for (int index : omega_free_) {
        result[static_cast<Eigen::Index>(cursor++)] =
          native_gradient[omega_offset + index] *
          parameters.omega[static_cast<std::size_t>(index)];
      }
    }
    if (cursor != dimension() || !result.allFinite()) {
      throw std::runtime_error("Native stochastic gradient mapping failed.");
    }
    return result;
  }

  Matrix omega_covariance(
      const StochasticBayesParameters& parameters) const {
    Matrix covariance = Matrix::Zero(n_eta_base_, n_eta_base_);
    if (omega_rows_.size() != parameters.omega.size()) {
      throw std::invalid_argument("Native BAYES OMEGA dimensions changed.");
    }
    for (std::size_t entry = 0; entry < parameters.omega.size(); ++entry) {
      covariance(omega_rows_[entry], omega_cols_[entry]) =
        parameters.omega[entry];
      covariance(omega_cols_[entry], omega_rows_[entry]) =
        parameters.omega[entry];
    }
    return covariance;
  }

 private:

};

struct StochasticMuConfig {
  bool active = false;
  std::vector<int> theta;
  std::vector<std::string> links;
  std::vector<Matrix> design_columns;

  StochasticMuConfig() = default;



  Vector beta(const StochasticBayesParameters& parameters) const {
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

  void set_beta(StochasticBayesParameters& parameters, const Vector& value) const {
    for (std::size_t column = 0; column < theta.size(); ++column) {
      parameters.theta[static_cast<std::size_t>(theta[column])] =
        links[column] == "log" ?
          std::exp(value[static_cast<Eigen::Index>(column)]) :
          value[static_cast<Eigen::Index>(column)];
    }
  }

  Matrix recenter(
      const Matrix& eta, const Vector& old_beta,
      const Vector& new_beta) const {
    Matrix result = eta;
    for (std::size_t column = 0; column < design_columns.size(); ++column) {
      result += design_columns[column] *
        (old_beta[static_cast<Eigen::Index>(column)] -
         new_beta[static_cast<Eigen::Index>(column)]);
    }
    return result;
  }

  double log_native_jacobian(
      const StochasticBayesParameters& parameters) const {
    double result = 0.0;
    for (std::size_t column = 0; column < theta.size(); ++column) {
      if (links[column] == "log") {
        result -= std::log(
          parameters.theta[static_cast<std::size_t>(theta[column])]);
      }
    }
    return result;
  }
};

struct NativeGqEvaluation {
  double value = 1e100;
  Vector native_gradient;
  Matrix modes;
  std::vector<double> effective_points;
  std::vector<double> cancellation_ratio;
  bool valid = false;
  long long node_evaluations = 0;
};
